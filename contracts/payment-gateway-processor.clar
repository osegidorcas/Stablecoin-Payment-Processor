;; Payment Gateway Processor
;; Stablecoin payment processing with instant settlement

(define-constant err-not-authorized (err u101))
(define-constant err-insufficient-balance (err u102))

(define-data-var payment-counter uint u0)

(define-map merchants
  principal
  { active: bool, total-processed: uint, settlement-address: principal }
)

(define-map payments
  uint
  { merchant: principal, customer: principal, amount: uint, timestamp: uint, settled: bool }
)

(define-map merchant-balances
  principal
  { pending: uint, settled: uint }
)

(define-read-only (get-merchant (merchant principal))
  (map-get? merchants merchant)
)

(define-read-only (get-payment (payment-id uint))
  (map-get? payments payment-id)
)

(define-read-only (get-balance (merchant principal))
  (default-to { pending: u0, settled: u0 } (map-get? merchant-balances merchant))
)

(define-public (register-merchant (settlement-address principal))
  (begin
    (map-set merchants tx-sender {
      active: true,
      total-processed: u0,
      settlement-address: settlement-address
    })
    (ok true)
  )
)

(define-public (process-payment (merchant principal) (amount uint))
  (let ((payment-id (+ (var-get payment-counter) u1))
        (merchant-data (unwrap! (map-get? merchants merchant) err-not-authorized))
        (balance (get-balance merchant)))
    (asserts! (get active merchant-data) err-not-authorized)
    (map-set payments payment-id {
      merchant: merchant,
      customer: tx-sender,
      amount: amount,
      timestamp: stacks-block-height,
      settled: false
    })
    (map-set merchant-balances merchant
      { pending: (+ (get pending balance) amount), settled: (get settled balance) }
    )
    (map-set merchants merchant
      (merge merchant-data { total-processed: (+ (get total-processed merchant-data) u1) })
    )
    (var-set payment-counter payment-id)
    (ok payment-id)
  )
)

(define-public (settle-to-merchant (merchant principal))
  (let ((balance (get-balance merchant)))
    (asserts! (> (get pending balance) u0) err-insufficient-balance)
    (map-set merchant-balances merchant
      { pending: u0, settled: (+ (get settled balance) (get pending balance)) }
    )
    (ok (get pending balance))
  )
)

(define-public (withdraw-settled (amount uint))
  (let ((balance (get-balance tx-sender)))
    (asserts! (>= (get settled balance) amount) err-insufficient-balance)
    (map-set merchant-balances tx-sender
      { pending: (get pending balance), settled: (- (get settled balance) amount) }
    )
    (ok true)
  )
)
