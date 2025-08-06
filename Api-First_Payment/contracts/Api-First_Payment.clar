;; API-First Payment Infrastructure Smart Contract
;; Built with Clarity for Stacks Blockchain

;; Define constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-insufficient-balance (err u101))
(define-constant err-invalid-amount (err u102))
(define-constant err-payment-not-found (err u103))
(define-constant err-payment-already-processed (err u104))
(define-constant err-unauthorized-merchant (err u105))
(define-constant err-payment-expired (err u106))
(define-constant err-invalid-recipient (err u107))

;; Define data variables
(define-data-var payment-counter uint u0)
(define-data-var platform-fee-rate uint u25) ;; 0.25% (25/10000)
(define-data-var min-payment-amount uint u1000000) ;; 1 STX minimum
(define-data-var current-timestamp uint u0) ;; Custom timestamp counter
(define-data-var sequence-number uint u0) ;; Global sequence for ordering

;; Define data maps
(define-map payments
  { payment-id: uint }
  {
    merchant: principal,
    customer: principal,
    amount: uint,
    fee: uint,
    status: (string-ascii 20),
    created-at: uint,
    expires-at: uint,
    description: (string-ascii 256),
    currency: (string-ascii 10),
    metadata: (string-ascii 512),
    sequence: uint
  }
)

(define-map merchant-balances
  { merchant: principal }
  { balance: uint, total-received: uint, payment-count: uint }
)

(define-map authorized-merchants
  { merchant: principal }
  { 
    active: bool,
    registered-at: uint,
    api-key-hash: (buff 32),
    webhook-url: (string-ascii 256),
    business-name: (string-ascii 100),
    sequence: uint
  }
)

(define-map payment-methods
  { payment-id: uint }
  {
    method-type: (string-ascii 20),
    processor: (string-ascii 50),
    external-tx-id: (string-ascii 100)
  }
)

(define-map refunds
  { refund-id: uint }
  {
    payment-id: uint,
    amount: uint,
    reason: (string-ascii 256),
    processed-at: uint,
    processed-by: principal,
    sequence: uint
  }
)

;; Payment status constants
(define-constant payment-pending "pending")
(define-constant payment-completed "completed")
(define-constant payment-failed "failed")
(define-constant payment-refunded "refunded")
(define-constant payment-expired "expired")

;; Utility function to increment timestamp
(define-private (get-next-timestamp)
  (let ((next-time (+ (var-get current-timestamp) u1)))
    (var-set current-timestamp next-time)
    next-time))

;; Utility function to increment sequence
(define-private (get-next-sequence)
  (let ((next-seq (+ (var-get sequence-number) u1)))
    (var-set sequence-number next-seq)
    next-seq))

;; Public functions for API endpoints

;; Merchant registration endpoint
(define-public (register-merchant 
  (api-key-hash (buff 32))
  (webhook-url (string-ascii 256))
  (business-name (string-ascii 100)))
  (let ((merchant tx-sender)
        (registration-time (get-next-timestamp))
        (seq (get-next-sequence)))
    (asserts! (is-none (map-get? authorized-merchants { merchant: merchant })) 
              (err u108)) ;; Merchant already registered
    (map-set authorized-merchants
      { merchant: merchant }
      {
        active: true,
        registered-at: registration-time,
        api-key-hash: api-key-hash,
        webhook-url: webhook-url,
        business-name: business-name,
        sequence: seq
      })
    (map-set merchant-balances
      { merchant: merchant }
      { balance: u0, total-received: u0, payment-count: u0 })
    (ok { merchant: merchant, registered-at: registration-time, sequence: seq })))

;; Create payment endpoint
(define-public (create-payment
  (customer principal)
  (amount uint)
  (description (string-ascii 256))
  (currency (string-ascii 10))
  (expires-in-units uint) ;; Duration units instead of absolute time
  (metadata (string-ascii 512)))
  (let (
    (merchant tx-sender)
    (payment-id (+ (var-get payment-counter) u1))
    (fee (calculate-fee amount))
    (created-time (get-next-timestamp))
    (expires-time (+ created-time expires-in-units))
    (seq (get-next-sequence))
  )
    ;; Validate merchant authorization
    (asserts! (is-merchant-active merchant) err-unauthorized-merchant)
    ;; Validate amount
    (asserts! (>= amount (var-get min-payment-amount)) err-invalid-amount)
    ;; Validate customer
    (asserts! (not (is-eq customer merchant)) err-invalid-recipient)
    
    ;; Create payment record
    (map-set payments
      { payment-id: payment-id }
      {
        merchant: merchant,
        customer: customer,
        amount: amount,
        fee: fee,
        status: payment-pending,
        created-at: created-time,
        expires-at: expires-time,
        description: description,
        currency: currency,
        metadata: metadata,
        sequence: seq
      })
    
    ;; Update payment counter
    (var-set payment-counter payment-id)
    
    (ok {
      payment-id: payment-id,
      amount: amount,
      fee: fee,
      created-at: created-time,
      expires-at: expires-time,
      sequence: seq
    })))

;; Process payment endpoint
(define-public (process-payment
  (payment-id uint)
  (method-type (string-ascii 20))
  (processor (string-ascii 50))
  (external-tx-id (string-ascii 100)))
  (let (
    (payment-data (unwrap! (map-get? payments { payment-id: payment-id }) 
                           err-payment-not-found))
    (customer tx-sender)
    (current-time (var-get current-timestamp))
  )
    ;; Validate customer authorization
    (asserts! (is-eq customer (get customer payment-data)) err-unauthorized-merchant)
    ;; Check payment status
    (asserts! (is-eq (get status payment-data) payment-pending) err-payment-already-processed)
    ;; Check expiration using timestamp comparison
    (asserts! (<= current-time (get expires-at payment-data)) err-payment-expired)
    ;; Validate customer balance for STX payments
    (asserts! (>= (stx-get-balance customer) (get amount payment-data)) 
              err-insufficient-balance)
    
    ;; Transfer payment amount to contract (escrow)
    (try! (stx-transfer? (get amount payment-data) customer (as-contract tx-sender)))
    
    ;; Record payment method
    (map-set payment-methods
      { payment-id: payment-id }
      {
        method-type: method-type,
        processor: processor,
        external-tx-id: external-tx-id
      })
    
    ;; Update payment status
    (map-set payments
      { payment-id: payment-id }
      (merge payment-data { status: payment-completed }))
    
    ;; Update merchant balance
    (let (
      (merchant (get merchant payment-data))
      (net-amount (- (get amount payment-data) (get fee payment-data)))
      (current-balance (default-to { balance: u0, total-received: u0, payment-count: u0 }
                                   (map-get? merchant-balances { merchant: merchant })))
    )
      (map-set merchant-balances
        { merchant: merchant }
        {
          balance: (+ (get balance current-balance) net-amount),
          total-received: (+ (get total-received current-balance) (get amount payment-data)),
          payment-count: (+ (get payment-count current-balance) u1)
        }))
    
    (ok { payment-id: payment-id, status: payment-completed, processed-at: (get-next-timestamp) })))

;; Merchant withdrawal endpoint
(define-public (withdraw-funds (amount uint))
  (let (
    (merchant tx-sender)
    (merchant-balance-data (unwrap! (map-get? merchant-balances { merchant: merchant })
                                    err-unauthorized-merchant))
    (available-balance (get balance merchant-balance-data))
    (withdrawal-time (get-next-timestamp))
  )
    ;; Validate withdrawal amount
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (<= amount available-balance) err-insufficient-balance)
    
    ;; Transfer funds to merchant
    (try! (as-contract (stx-transfer? amount tx-sender merchant)))
    
    ;; Update merchant balance
    (map-set merchant-balances
      { merchant: merchant }
      (merge merchant-balance-data { balance: (- available-balance amount) }))
    
    (ok { 
      withdrawn: amount, 
      remaining-balance: (- available-balance amount),
      processed-at: withdrawal-time
    })))

;; Refund payment endpoint
(define-public (refund-payment (payment-id uint) (refund-amount uint) (reason (string-ascii 256)))
  (let (
    (merchant tx-sender)
    (payment-data (unwrap! (map-get? payments { payment-id: payment-id })
                           err-payment-not-found))
    (refund-id (+ (var-get payment-counter) u1))
    (refund-time (get-next-timestamp))
    (seq (get-next-sequence))
  )
    ;; Validate merchant authorization
    (asserts! (is-eq merchant (get merchant payment-data)) err-unauthorized-merchant)
    ;; Validate payment status
    (asserts! (is-eq (get status payment-data) payment-completed) err-payment-already-processed)
    ;; Validate refund amount
    (asserts! (<= refund-amount (get amount payment-data)) err-invalid-amount)
    
    ;; Process refund transfer
    (try! (as-contract (stx-transfer? refund-amount tx-sender (get customer payment-data))))
    
    ;; Record refund
    (map-set refunds
      { refund-id: refund-id }
      {
        payment-id: payment-id,
        amount: refund-amount,
        reason: reason,
        processed-at: refund-time,
        processed-by: merchant,
        sequence: seq
      })
    
    ;; Update payment status if full refund
    (if (is-eq refund-amount (get amount payment-data))
        (map-set payments
          { payment-id: payment-id }
          (merge payment-data { status: payment-refunded }))
        true)
    
    ;; Update merchant balance
    (let (
      (current-balance (unwrap! (map-get? merchant-balances { merchant: merchant })
                                err-unauthorized-merchant))
    )
      (map-set merchant-balances
        { merchant: merchant }
        (merge current-balance { balance: (- (get balance current-balance) refund-amount) })))
    
    (ok { 
      refund-id: refund-id, 
      amount: refund-amount,
      processed-at: refund-time,
      sequence: seq
    })))

;; Manual expiry function since we can't rely on automatic block height
(define-public (expire-payment (payment-id uint))
  (let (
    (payment-data (unwrap! (map-get? payments { payment-id: payment-id })
                           err-payment-not-found))
    (current-time (var-get current-timestamp))
  )
    ;; Check if payment is expired and still pending
    (asserts! (is-eq (get status payment-data) payment-pending) err-payment-already-processed)
    (asserts! (> current-time (get expires-at payment-data)) (err u109)) ;; Not expired yet
    
    ;; Update payment status to expired
    (map-set payments
      { payment-id: payment-id }
      (merge payment-data { status: payment-expired }))
    
    (ok { payment-id: payment-id, status: payment-expired })))

;; Read-only functions for API queries

;; Get payment details
(define-read-only (get-payment (payment-id uint))
  (map-get? payments { payment-id: payment-id }))

;; Get merchant balance
(define-read-only (get-merchant-balance (merchant principal))
  (map-get? merchant-balances { merchant: merchant }))

;; Get merchant info
(define-read-only (get-merchant-info (merchant principal))
  (map-get? authorized-merchants { merchant: merchant }))

;; Get payment method details
(define-read-only (get-payment-method (payment-id uint))
  (map-get? payment-methods { payment-id: payment-id }))

;; Get refund details
(define-read-only (get-refund (refund-id uint))
  (map-get? refunds { refund-id: refund-id }))

;; Get platform statistics
(define-read-only (get-platform-stats)
  {
    total-payments: (var-get payment-counter),
    platform-fee-rate: (var-get platform-fee-rate),
    min-payment-amount: (var-get min-payment-amount),
    current-timestamp: (var-get current-timestamp),
    current-sequence: (var-get sequence-number)
  })

;; Get current timestamp
(define-read-only (get-current-time)
  (var-get current-timestamp))

;; Advance timestamp (for testing and manual time progression)
(define-public (advance-time (units uint))
  (let ((new-time (+ (var-get current-timestamp) units)))
    (var-set current-timestamp new-time)
    (ok new-time)))

;; Utility functions

;; Calculate fee based on amount
(define-read-only (calculate-fee (amount uint))
  (/ (* amount (var-get platform-fee-rate)) u10000))

;; Check if merchant is active
(define-read-only (is-merchant-active (merchant principal))
  (match (map-get? authorized-merchants { merchant: merchant })
    merchant-data (get active merchant-data)
    false))

;; Validate payment status and expiration
(define-read-only (is-payment-valid (payment-id uint))
  (match (map-get? payments { payment-id: payment-id })
    payment-data (and 
                  (is-eq (get status payment-data) payment-pending)
                  (<= (var-get current-timestamp) (get expires-at payment-data)))
    false))

;; Check if payment is expired
(define-read-only (is-payment-expired (payment-id uint))
  (match (map-get? payments { payment-id: payment-id })
    payment-data (> (var-get current-timestamp) (get expires-at payment-data))
    false))

;; Administrative functions (owner only)

;; Update platform fee
(define-public (update-platform-fee (new-fee-rate uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee-rate u1000) err-invalid-amount) ;; Max 10%
    (var-set platform-fee-rate new-fee-rate)
    (ok new-fee-rate)))

;; Update minimum payment amount
(define-public (update-min-payment (new-min uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set min-payment-amount new-min)
    (ok new-min)))

;; Deactivate merchant
(define-public (deactivate-merchant (merchant principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (match (map-get? authorized-merchants { merchant: merchant })
      merchant-data (begin
                      (map-set authorized-merchants
                        { merchant: merchant }
                        (merge merchant-data { active: false }))
                      (ok true))
      err-unauthorized-merchant)))

;; Emergency pause functionality
(define-data-var contract-paused bool false)

(define-public (pause-contract)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set contract-paused true)
    (ok true)))

(define-public (unpause-contract)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set contract-paused false)
    (ok true)))

(define-read-only (is-contract-paused)
  (var-get contract-paused))

;; Batch operations for efficiency

;; Get multiple payments at once
(define-read-only (get-payments-batch (payment-ids (list 10 uint)))
  (map get-payment payment-ids))

;; Contract initialization
(begin
  ;; Set initial values
  (var-set payment-counter u0)
  (var-set platform-fee-rate u25) ;; 0.25%
  (var-set min-payment-amount u1000000) ;; 1 STX
  (var-set contract-paused false)
  (var-set current-timestamp u1000000) ;; Start with a reasonable timestamp
  (var-set sequence-number u0)
)