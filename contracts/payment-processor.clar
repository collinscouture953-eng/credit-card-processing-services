;; Credit Card Payment Processor
;; Smart contract for merchant services and payment processing operations

;; Error constants
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_TRANSACTION_NOT_FOUND (err u101))
(define-constant ERR_INSUFFICIENT_FUNDS (err u102))
(define-constant ERR_INVALID_CARD (err u103))
(define-constant ERR_DISPUTE_EXISTS (err u104))

;; Data variables
(define-data-var contract-owner principal tx-sender)
(define-data-var transaction-id-counter uint u0)
(define-data-var merchant-id-counter uint u0)
(define-data-var dispute-id-counter uint u0)

;; Transaction status constants
(define-constant STATUS_PENDING u1)
(define-constant STATUS_AUTHORIZED u2)
(define-constant STATUS_SETTLED u3)
(define-constant STATUS_DECLINED u4)
(define-constant STATUS_DISPUTED u5)
(define-constant STATUS_REFUNDED u6)
(define-constant STATUS_RESOLVED u7)

;; Data maps
(define-map merchants
  uint
  {
    merchant-name: (string-ascii 40),
    business-type: (string-ascii 20),
    processing-rate: uint,
    monthly-volume: uint,
    risk-level: (string-ascii 10),
    is-active: bool,
    registered-by: principal,
    created-at: uint
  }
)

(define-map transactions
  uint
  {
    merchant-id: uint,
    card-last-four: (string-ascii 4),
    amount: uint,
    currency: (string-ascii 3),
    authorization-code: (string-ascii 10),
    transaction-type: (string-ascii 15),
    status: uint,
    settlement-date: (optional uint),
    processing-fee: uint,
    created-at: uint
  }
)

(define-map disputes
  uint
  {
    transaction-id: uint,
    dispute-type: (string-ascii 20),
    dispute-amount: uint,
    reason-code: (string-ascii 10),
    evidence-provided: bool,
    resolution-status: uint,
    created-by: principal,
    created-at: uint
  }
)

(define-map terminal-management
  uint
  {
    merchant-id: uint,
    terminal-id: (string-ascii 15),
    terminal-type: (string-ascii 20),
    is-active: bool,
    last-transaction: (optional uint),
    daily-limit: uint,
    current-daily-volume: uint
  }
)

;; Authorization check
(define-private (is-authorized (caller principal))
  (or (is-eq caller (var-get contract-owner))
      (is-some (map-get? merchants u1))))

;; Register merchant
(define-public (register-merchant (merchant-name (string-ascii 40)) (business-type (string-ascii 20)) (processing-rate uint) (risk-level (string-ascii 10)))
  (let ((merchant-id (+ (var-get merchant-id-counter) u1)))
    (if (is-authorized tx-sender)
      (begin
        (map-set merchants merchant-id {
          merchant-name: merchant-name,
          business-type: business-type,
          processing-rate: processing-rate,
          monthly-volume: u0,
          risk-level: risk-level,
          is-active: true,
          registered-by: tx-sender,
          created-at: stacks-block-height
        })
        (var-set merchant-id-counter merchant-id)
        (ok merchant-id))
      ERR_NOT_AUTHORIZED)))

;; Process transaction
(define-public (process-transaction (merchant-id uint) (card-last-four (string-ascii 4)) (amount uint) (currency (string-ascii 3)) (authorization-code (string-ascii 10)) (transaction-type (string-ascii 15)))
  (match (map-get? merchants merchant-id)
    merchant-data
    (if (get is-active merchant-data)
      (let ((transaction-id (+ (var-get transaction-id-counter) u1))
            (processing-fee (/ (* amount (get processing-rate merchant-data)) u10000)))
        (map-set transactions transaction-id {
          merchant-id: merchant-id,
          card-last-four: card-last-four,
          amount: amount,
          currency: currency,
          authorization-code: authorization-code,
          transaction-type: transaction-type,
          status: STATUS_AUTHORIZED,
          settlement-date: none,
          processing-fee: processing-fee,
          created-at: stacks-block-height
        })
        (var-set transaction-id-counter transaction-id)
        (ok transaction-id))
      ERR_INVALID_CARD)
    ERR_TRANSACTION_NOT_FOUND))

;; Settle transaction
(define-public (settle-transaction (transaction-id uint))
  (match (map-get? transactions transaction-id)
    transaction-data
    (if (and (is-authorized tx-sender)
             (is-eq (get status transaction-data) STATUS_AUTHORIZED))
      (begin
        (map-set transactions transaction-id (merge transaction-data {
          status: STATUS_SETTLED,
          settlement-date: (some stacks-block-height)
        }))
        (ok true))
      ERR_NOT_AUTHORIZED)
    ERR_TRANSACTION_NOT_FOUND))

;; Create dispute
(define-public (create-dispute (transaction-id uint) (dispute-type (string-ascii 20)) (dispute-amount uint) (reason-code (string-ascii 10)))
  (match (map-get? transactions transaction-id)
    transaction-data
    (let ((dispute-id (+ (var-get dispute-id-counter) u1)))
      (map-set disputes dispute-id {
        transaction-id: transaction-id,
        dispute-type: dispute-type,
        dispute-amount: dispute-amount,
        reason-code: reason-code,
        evidence-provided: false,
        resolution-status: STATUS_PENDING,
        created-by: tx-sender,
        created-at: stacks-block-height
      })
      (map-set transactions transaction-id (merge transaction-data { status: STATUS_DISPUTED }))
      (var-set dispute-id-counter dispute-id)
      (ok dispute-id))
    ERR_TRANSACTION_NOT_FOUND))

;; Submit dispute evidence
(define-public (submit-evidence (dispute-id uint))
  (match (map-get? disputes dispute-id)
    dispute-data
    (if (is-eq tx-sender (get created-by dispute-data))
      (begin
        (map-set disputes dispute-id (merge dispute-data { evidence-provided: true }))
        (ok true))
      ERR_NOT_AUTHORIZED)
    ERR_DISPUTE_EXISTS))

;; Resolve dispute
(define-public (resolve-dispute (dispute-id uint) (resolution-status uint))
  (match (map-get? disputes dispute-id)
    dispute-data
    (if (is-authorized tx-sender)
      (begin
        (map-set disputes dispute-id (merge dispute-data { resolution-status: resolution-status }))
        (match (map-get? transactions (get transaction-id dispute-data))
          transaction-data
          (map-set transactions (get transaction-id dispute-data) (merge transaction-data {
            status: (if (is-eq resolution-status STATUS_RESOLVED) STATUS_SETTLED STATUS_DISPUTED)
          }))
          true)
        (ok true))
      ERR_NOT_AUTHORIZED)
    ERR_DISPUTE_EXISTS))

;; Register terminal
(define-public (register-terminal (merchant-id uint) (terminal-id (string-ascii 15)) (terminal-type (string-ascii 20)) (daily-limit uint))
  (match (map-get? merchants merchant-id)
    merchant-data
    (if (is-authorized tx-sender)
      (begin
        (map-set terminal-management merchant-id {
          merchant-id: merchant-id,
          terminal-id: terminal-id,
          terminal-type: terminal-type,
          is-active: true,
          last-transaction: none,
          daily-limit: daily-limit,
          current-daily-volume: u0
        })
        (ok true))
      ERR_NOT_AUTHORIZED)
    ERR_TRANSACTION_NOT_FOUND))

;; Update merchant volume
(define-public (update-merchant-volume (merchant-id uint) (new-volume uint))
  (match (map-get? merchants merchant-id)
    merchant-data
    (if (is-authorized tx-sender)
      (begin
        (map-set merchants merchant-id (merge merchant-data { monthly-volume: new-volume }))
        (ok true))
      ERR_NOT_AUTHORIZED)
    ERR_TRANSACTION_NOT_FOUND))

;; Process refund
(define-public (process-refund (transaction-id uint) (refund-amount uint))
  (match (map-get? transactions transaction-id)
    transaction-data
    (if (and (is-authorized tx-sender)
             (is-eq (get status transaction-data) STATUS_SETTLED)
             (<= refund-amount (get amount transaction-data)))
      (begin
        (map-set transactions transaction-id (merge transaction-data { status: STATUS_REFUNDED }))
        (ok refund-amount))
      ERR_NOT_AUTHORIZED)
    ERR_TRANSACTION_NOT_FOUND))

;; Read-only functions
(define-read-only (get-merchant (merchant-id uint))
  (map-get? merchants merchant-id))

(define-read-only (get-transaction (transaction-id uint))
  (map-get? transactions transaction-id))

(define-read-only (get-dispute (dispute-id uint))
  (map-get? disputes dispute-id))

(define-read-only (get-terminal (merchant-id uint))
  (map-get? terminal-management merchant-id))

(define-read-only (get-transaction-count)
  (var-get transaction-id-counter))

(define-read-only (get-merchant-count)
  (var-get merchant-id-counter))


;; title: payment-processor
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

