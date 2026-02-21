;; title: engineering_firm_project_billing
;; version: 1.0.0
;; summary: Smart contract for Engineering Firm Project Billing

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-AMOUNT u400)
(define-constant ERR-PROJECT-CLOSED u403)
(define-constant ERR-INSUFFICIENT-BALANCE u500)

(define-data-var next-project-id uint u1)
(define-data-var contract-owner principal tx-sender)

(define-map projects
  { project-id: uint }
  {
    client-address: principal,
    project-name: (string-ascii 100),
    status: (string-ascii 20),
    total-budget: uint,
    amount-billed: uint,
    created-at: uint,
    completed-at: uint
  }
)

(define-map invoices
  { invoice-id: uint }
  {
    project-id: uint,
    amount: uint,
    description: (string-ascii 200),
    invoice-date: uint,
    paid: bool
  }
)

(define-map project-engineers
  { project-id: uint, engineer: principal }
  { hours-allocated: uint, hourly-rate: uint }
)

(define-read-only (get-project (project-id uint))
  (map-get? projects { project-id: project-id })
)

(define-read-only (get-invoice (invoice-id uint))
  (map-get? invoices { invoice-id: invoice-id })
)

(define-read-only (get-project-balance (project-id uint))
  (match (map-get? projects { project-id: project-id })
    project-data
      (ok (- (get total-budget project-data) (get amount-billed project-data)))
    (err ERR-NOT-FOUND)
  )
)

(define-public (create-project
  (client-address principal)
  (project-name (string-ascii 100))
  (total-budget uint)
)
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (asserts! (> total-budget u0) (err ERR-INVALID-AMOUNT))
    (let ((new-id (var-get next-project-id)))
      (map-set projects
        { project-id: new-id }
        {
          client-address: client-address,
          project-name: project-name,
          status: "active",
          total-budget: total-budget,
          amount-billed: u0,
          created-at: burn-block-height,
          completed-at: u0
        }
      )
      (var-set next-project-id (+ new-id u1))
      (ok new-id)
    )
  )
)

(define-public (assign-engineer
  (project-id uint)
  (engineer principal)
  (hours-allocated uint)
  (hourly-rate uint)
)
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (asserts! (is-some (map-get? projects { project-id: project-id })) (err ERR-NOT-FOUND))
    (asserts! (> hours-allocated u0) (err ERR-INVALID-AMOUNT))
    (map-set project-engineers
      { project-id: project-id, engineer: engineer }
      { hours-allocated: hours-allocated, hourly-rate: hourly-rate }
    )
    (ok true)
  )
)

(define-public (submit-invoice
  (project-id uint)
  (amount uint)
  (description (string-ascii 200))
)
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (match (map-get? projects { project-id: project-id })
      project-data
        (begin
          (asserts! (is-eq (get status project-data) "active") (err ERR-PROJECT-CLOSED))
          (asserts! (<= (+ (get amount-billed project-data) amount) (get total-budget project-data)) (err ERR-INVALID-AMOUNT))
          (let ((invoice-id (+ project-id burn-block-height)))
            (map-set invoices
              { invoice-id: invoice-id }
              {
                project-id: project-id,
                amount: amount,
                description: description,
                invoice-date: burn-block-height,
                paid: false
              }
            )
            (map-set projects
              { project-id: project-id }
              (merge project-data { amount-billed: (+ (get amount-billed project-data) amount) })
            )
            (ok invoice-id)
          )
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (mark-invoice-paid (invoice-id uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (match (map-get? invoices { invoice-id: invoice-id })
      invoice-data
        (begin
          (map-set invoices
            { invoice-id: invoice-id }
            (merge invoice-data { paid: true })
          )
          (ok true)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (close-project (project-id uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (match (map-get? projects { project-id: project-id })
      project-data
        (begin
          (map-set projects
            { project-id: project-id }
            (merge project-data { status: "closed", completed-at: burn-block-height })
          )
          (ok true)
        )
      (err ERR-NOT-FOUND)
    )
  )
)
