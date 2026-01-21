;; Cache-Zenith Supply Chain Smart Contract
;; A supply chain transparency and compliance verification system

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-compliance-failed (err u104))

;; Data Variables
(define-data-var compliance-threshold uint u75)

;; Data Maps
(define-map products
  { product-id: (string-ascii 64) }
  {
    manufacturer: principal,
    batch-id: (string-ascii 64),
    timestamp: uint,
    carbon-footprint: uint,
    compliance-score: uint,
    is-recalled: bool
  }
)

(define-map validators
  { validator: principal }
  { 
    is-active: bool,
    audits-completed: uint
  }
)

(define-map compliance-checkpoints
  { product-id: (string-ascii 64), checkpoint-id: uint }
  {
    checkpoint-name: (string-ascii 64),
    passed: bool,
    verified-by: principal,
    timestamp: uint
  }
)

(define-map escrow-payments
  { product-id: (string-ascii 64) }
  {
    amount: uint,
    buyer: principal,
    seller: principal,
    is-released: bool,
    checkpoints-required: uint,
    checkpoints-passed: uint
  }
)

;; Read-only functions
(define-read-only (get-product (product-id (string-ascii 64)))
  (ok (map-get? products { product-id: product-id }))
)

(define-read-only (is-validator (address principal))
  (match (map-get? validators { validator: address })
    validator-info (ok (get is-active validator-info))
    (ok false)
  )
)

(define-read-only (get-compliance-score (product-id (string-ascii 64)))
  (match (map-get? products { product-id: product-id })
    product (ok (get compliance-score product))
    err-not-found
  )
)

(define-read-only (get-escrow-status (product-id (string-ascii 64)))
  (ok (map-get? escrow-payments { product-id: product-id }))
)

;; Public functions
(define-public (register-product 
  (product-id (string-ascii 64))
  (batch-id (string-ascii 64))
  (carbon-footprint uint))
  (let ((product-exists (map-get? products { product-id: product-id })))
    (asserts! (is-none product-exists) err-already-exists)
    (ok (map-set products
      { product-id: product-id }
      {
        manufacturer: tx-sender,
        batch-id: batch-id,
        timestamp: block-height,
        carbon-footprint: carbon-footprint,
        compliance-score: u0,
        is-recalled: false
      }
    ))
  )
)

(define-public (add-validator (validator principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set validators
      { validator: validator }
      { is-active: true, audits-completed: u0 }
    ))
  )
)

(define-public (verify-compliance-checkpoint
  (product-id (string-ascii 64))
  (checkpoint-id uint)
  (checkpoint-name (string-ascii 64))
  (passed bool))
  (let (
    (product (unwrap! (map-get? products { product-id: product-id }) err-not-found))
    (validator-info (unwrap! (map-get? validators { validator: tx-sender }) err-unauthorized))
  )
    (asserts! (get is-active validator-info) err-unauthorized)
    (map-set compliance-checkpoints
      { product-id: product-id, checkpoint-id: checkpoint-id }
      {
        checkpoint-name: checkpoint-name,
        passed: passed,
        verified-by: tx-sender,
        timestamp: block-height
      }
    )
    (map-set validators
      { validator: tx-sender }
      (merge validator-info { audits-completed: (+ (get audits-completed validator-info) u1) })
    )
    (ok true)
  )
)

(define-public (update-compliance-score 
  (product-id (string-ascii 64))
  (new-score uint))
  (let ((product (unwrap! (map-get? products { product-id: product-id }) err-not-found)))
    (asserts! (is-eq tx-sender (get manufacturer product)) err-unauthorized)
    (ok (map-set products
      { product-id: product-id }
      (merge product { compliance-score: new-score })
    ))
  )
)

(define-public (recall-product (product-id (string-ascii 64)))
  (let ((product (unwrap! (map-get? products { product-id: product-id }) err-not-found)))
    (asserts! (is-eq tx-sender (get manufacturer product)) err-unauthorized)
    (ok (map-set products
      { product-id: product-id }
      (merge product { is-recalled: true })
    ))
  )
)

(define-public (create-escrow
  (product-id (string-ascii 64))
  (amount uint)
  (seller principal)
  (checkpoints-required uint))
  (let ((product (unwrap! (map-get? products { product-id: product-id }) err-not-found)))
    (asserts! (not (get is-recalled product)) err-compliance-failed)
    (ok (map-set escrow-payments
      { product-id: product-id }
      {
        amount: amount,
        buyer: tx-sender,
        seller: seller,
        is-released: false,
        checkpoints-required: checkpoints-required,
        checkpoints-passed: u0
      }
    ))
  )
)

(define-public (increment-checkpoint-progress (product-id (string-ascii 64)))
  (let (
    (escrow (unwrap! (map-get? escrow-payments { product-id: product-id }) err-not-found))
    (validator-info (unwrap! (map-get? validators { validator: tx-sender }) err-unauthorized))
  )
    (asserts! (get is-active validator-info) err-unauthorized)
    (asserts! (not (get is-released escrow)) err-compliance-failed)
    (ok (map-set escrow-payments
      { product-id: product-id }
      (merge escrow { 
        checkpoints-passed: (+ (get checkpoints-passed escrow) u1)
      })
    ))
  )
)

(define-public (release-escrow (product-id (string-ascii 64)))
  (let (
    (escrow (unwrap! (map-get? escrow-payments { product-id: product-id }) err-not-found))
    (product (unwrap! (map-get? products { product-id: product-id }) err-not-found))
  )
    (asserts! (is-eq tx-sender (get buyer escrow)) err-unauthorized)
    (asserts! (not (get is-recalled product)) err-compliance-failed)
    (asserts! (>= (get checkpoints-passed escrow) (get checkpoints-required escrow)) err-compliance-failed)
    (asserts! (>= (get compliance-score product) (var-get compliance-threshold)) err-compliance-failed)
    (ok (map-set escrow-payments
      { product-id: product-id }
      (merge escrow { is-released: true })
    ))
  )
)

(define-public (set-compliance-threshold (new-threshold uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (var-set compliance-threshold new-threshold))
  )
)