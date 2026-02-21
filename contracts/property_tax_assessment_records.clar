;; title: property_tax_assessment_records
;; version: 1.0.0
;; summary: Smart contract for Property Tax Assessment Records

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-INVALID-INPUT (err u400))
(define-constant ERR-DUPLICATE-PROPERTY (err u409))
(define-constant ERR-ASSESSMENT-NOT-DUE (err u412))

(define-data-var total-properties uint u0)
(define-data-var assessment-fee uint u10000)
(define-data-var min-reassessment-blocks uint u52560)

(define-map properties
  { property-id: uint }
  {
    owner: principal,
    address: (string-ascii 256),
    market-value: uint,
    assessed-value: uint,
    tax-rate: uint,
    last-assessment-block: uint,
    assessment-status: (string-ascii 32)
  }
)

(define-map assessors
  { assessor: principal }
  {
    authorized: bool,
    total-assessments: uint,
    created-block: uint
  }
)

(define-map tax-payments
  { property-id: uint, year: uint }
  {
    amount-due: uint,
    amount-paid: uint,
    payment-date: uint,
    status: (string-ascii 32)
  }
)

(define-read-only (get-property (property-id uint))
  (map-get? properties { property-id: property-id })
)

(define-read-only (get-total-properties)
  (var-get total-properties)
)

(define-read-only (get-assessor-info (assessor principal))
  (map-get? assessors { assessor: assessor })
)

(define-read-only (calculate-annual-tax (property-id uint))
  (match (map-get? properties { property-id: property-id })
    property
    (ok (/ (* (get assessed-value property) (get tax-rate property)) u10000))
    ERR-NOT-FOUND
  )
)

(define-read-only (get-assessment-due-status (property-id uint))
  (match (map-get? properties { property-id: property-id })
    property
    (ok (>= (- burn-block-height (get last-assessment-block property)) (var-get min-reassessment-blocks)))
    ERR-NOT-FOUND
  )
)

(define-public (register-property
  (property-id uint)
  (address (string-ascii 256))
  (market-value uint)
  (initial-tax-rate uint)
)
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (is-none (map-get? properties { property-id: property-id })) ERR-DUPLICATE-PROPERTY)
    (asserts! (> market-value u0) ERR-INVALID-INPUT)
    (map-set properties
      { property-id: property-id }
      {
        owner: tx-sender,
        address: address,
        market-value: market-value,
        assessed-value: market-value,
        tax-rate: initial-tax-rate,
        last-assessment-block: burn-block-height,
        assessment-status: "active"
      }
    )
    (var-set total-properties (+ (var-get total-properties) u1))
    (ok property-id)
  )
)

(define-public (authorize-assessor (assessor principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (map-set assessors
      { assessor: assessor }
      {
        authorized: true,
        total-assessments: u0,
        created-block: burn-block-height
      }
    )
    (ok true)
  )
)

(define-public (reassess-property
  (property-id uint)
  (new-market-value uint)
  (new-assessed-value uint)
)
  (let ((property (unwrap! (map-get? properties { property-id: property-id }) ERR-NOT-FOUND))
        (assessor-data (unwrap! (map-get? assessors { assessor: tx-sender }) ERR-UNAUTHORIZED)))
    (begin
      (asserts! (get authorized assessor-data) ERR-UNAUTHORIZED)
      (asserts! (>= (- burn-block-height (get last-assessment-block property)) (var-get min-reassessment-blocks)) ERR-ASSESSMENT-NOT-DUE)
      (asserts! (> new-assessed-value u0) ERR-INVALID-INPUT)
      (map-set properties
        { property-id: property-id }
        (merge property
          {
            market-value: new-market-value,
            assessed-value: new-assessed-value,
            last-assessment-block: burn-block-height,
            assessment-status: "reassessed"
          }
        )
      )
      (map-set assessors
        { assessor: tx-sender }
        (merge assessor-data
          { total-assessments: (+ (get total-assessments assessor-data) u1) }
        )
      )
      (ok true)
    )
  )
)

(define-public (record-tax-payment
  (property-id uint)
  (year uint)
  (amount-paid uint)
)
  (let ((property (unwrap! (map-get? properties { property-id: property-id }) ERR-NOT-FOUND))
        (current-tax (unwrap! (calculate-annual-tax property-id) ERR-NOT-FOUND)))
    (begin
      (asserts! (is-eq tx-sender (get owner property)) ERR-UNAUTHORIZED)
      (asserts! (> amount-paid u0) ERR-INVALID-INPUT)
      (map-set tax-payments
        { property-id: property-id, year: year }
        {
          amount-due: current-tax,
          amount-paid: amount-paid,
          payment-date: burn-block-height,
          status: (if (>= amount-paid current-tax) "paid" "partial")
        }
      )
      (ok true)
    )
  )
)

(define-public (update-tax-rate
  (property-id uint)
  (new-tax-rate uint)
)
  (let ((property (unwrap! (map-get? properties { property-id: property-id }) ERR-NOT-FOUND)))
    (begin
      (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
      (asserts! (> new-tax-rate u0) ERR-INVALID-INPUT)
      (map-set properties
        { property-id: property-id }
        (merge property { tax-rate: new-tax-rate })
      )
      (ok true)
    )
  )
)
