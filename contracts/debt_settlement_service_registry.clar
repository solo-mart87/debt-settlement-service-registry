;; title: debt_settlement_service_registry
;; version: 1.0.0
;; summary: Smart contract for Debt Settlement Service Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-AMOUNT u400)
(define-constant ERR-SERVICE-INACTIVE u403)

(define-data-var contract-owner principal tx-sender)
(define-data-var total-services uint u0)

(define-map services
  { service-id: uint }
  {
    provider: principal,
    name: (string-ascii 100),
    fee-percentage: uint,
    is-active: bool,
    created-at: uint,
    settlement-count: uint
  }
)

(define-map debts
  { debt-id: uint }
  {
    creditor: principal,
    debtor: principal,
    amount: uint,
    service-id: uint,
    settled: bool,
    created-at: uint
  }
)

(define-map provider-reputation
  { provider: principal }
  {
    total-settlements: uint,
    successful-settlements: uint,
    average-rating: uint
  }
)

(define-read-only (get-service (service-id uint))
  (map-get? services { service-id: service-id })
)

(define-read-only (get-debt (debt-id uint))
  (map-get? debts { debt-id: debt-id })
)

(define-read-only (get-provider-reputation (provider principal))
  (map-get? provider-reputation { provider: provider })
)

(define-public (register-service (name (string-ascii 100)) (fee-percentage uint))
  (let
    (
      (service-id (+ (var-get total-services) u1))
    )
    (if (> fee-percentage u100)
      (err ERR-INVALID-AMOUNT)
      (begin
        (map-set services
          { service-id: service-id }
          {
            provider: tx-sender,
            name: name,
            fee-percentage: fee-percentage,
            is-active: true,
            created-at: burn-block-height,
            settlement-count: u0
          }
        )
        (var-set total-services service-id)
        (ok service-id)
      )
    )
  )
)

(define-public (register-debt (debt-id uint) (debtor principal) (amount uint) (service-id uint))
  (let
    (
      (service (map-get? services { service-id: service-id }))
    )
    (if (is-none service)
      (err ERR-NOT-FOUND)
      (if (not (get is-active (unwrap-panic service)))
        (err ERR-SERVICE-INACTIVE)
        (if (is-some (map-get? debts { debt-id: debt-id }))
          (err ERR-ALREADY-EXISTS)
          (begin
            (map-set debts
              { debt-id: debt-id }
              {
                creditor: tx-sender,
                debtor: debtor,
                amount: amount,
                service-id: service-id,
                settled: false,
                created-at: burn-block-height
              }
            )
            (ok debt-id)
          )
        )
      )
    )
  )
)

(define-public (settle-debt (debt-id uint))
  (let
    (
      (debt (map-get? debts { debt-id: debt-id }))
      (service (map-get? services { service-id: (get service-id (unwrap-panic debt)) }))
    )
    (if (is-none debt)
      (err ERR-NOT-FOUND)
      (if (not (is-eq tx-sender (get debtor (unwrap-panic debt))))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set debts
            { debt-id: debt-id }
            (merge (unwrap-panic debt) { settled: true })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (deactivate-service (service-id uint))
  (let
    (
      (service (map-get? services { service-id: service-id }))
    )
    (if (is-none service)
      (err ERR-NOT-FOUND)
      (if (not (is-eq tx-sender (get provider (unwrap-panic service))))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set services
            { service-id: service-id }
            (merge (unwrap-panic service) { is-active: false })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (rate-provider (provider principal) (rating uint))
  (if (or (< rating u1) (> rating u5))
    (err ERR-INVALID-AMOUNT)
    (let
      (
        (current-rep (map-get? provider-reputation { provider: provider }))
      )
      (if (is-none current-rep)
        (begin
          (map-set provider-reputation
            { provider: provider }
            { total-settlements: u1, successful-settlements: u1, average-rating: rating }
          )
          (ok true)
        )
        (ok true)
      )
    )
  )
)
