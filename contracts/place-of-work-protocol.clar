;; Place of Work - Collaborative Space Management Protocol
;;
;; A decentralized marketplace for booking and managing collaborative workspaces.
;; This protocol enables users to list, book, and trade workspace time slots using STX tokens.


;; =============================
;; System Variables
;; =============================

;; Cancellation return percentage
(define-data-var cancellation-return-percentage uint u90)

;; Global system capacity (in time slots)
(define-data-var global-time-slot-capacity uint u10000)

;; Current system utilization (in time slots)
(define-data-var current-allocated-time-slots uint u0)

;; Cost per time slot in microSTX (1 STX = 1,000,000 microSTX)
(define-data-var time-slot-cost uint u500)

;; Maximum time slots per individual user
(define-data-var user-time-slot-limit uint u100)

;; Platform transaction fee percentage
(define-data-var platform-fee-percentage uint u5)


;; =============================
;; Error Code Definitions
;; =============================
(define-constant admin-account tx-sender)
(define-constant error-unauthorized (err u100))
(define-constant error-invalid-cost (err u103))
(define-constant error-invalid-time-period (err u104))
(define-constant error-invalid-percentage (err u105))
(define-constant error-refund-processing-failed (err u106))
(define-constant error-self-transaction (err u107))
(define-constant error-allocation-exceeded (err u108))
(define-constant error-invalid-allocation-limit (err u109))
(define-constant error-insufficient-time-slots (err u101))
(define-constant error-booking-failed (err u102))


;; =============================
;; Data Storage
;; =============================
;; User's reserved time slots
(define-map user-time-slot-holdings principal uint)

;; User's microSTX account balance within the protocol
(define-map user-microSTX-holdings principal uint)

;; User's time slots available for lease
(define-map time-slots-listing {owner: principal} {quantity: uint, rate: uint})

;; =============================
;; Helper Functions (Private)
;; =============================

;; Calculate platform service fee
(define-private (determine-service-fee (transaction-amount uint))
  (/ (* transaction-amount (var-get platform-fee-percentage)) u100))

;; Calculate refundable amount for cancellations
(define-private (determine-refundable-amount (time-slot-quantity uint))
  (/ (* time-slot-quantity (var-get time-slot-cost) (var-get cancellation-return-percentage)) u100))

;; Update global time slot allocation tracking
(define-private (adjust-global-time-slot-allocation (adjustment-amount int))
  (let (
    (existing-allocation (var-get current-allocated-time-slots))
    (updated-allocation (if (< adjustment-amount 0)
                         (if (>= existing-allocation (to-uint (- 0 adjustment-amount)))
                             (- existing-allocation (to-uint (- 0 adjustment-amount)))
                             u0)
                         (+ existing-allocation (to-uint adjustment-amount))))
  )
    (asserts! (<= updated-allocation (var-get global-time-slot-capacity)) error-allocation-exceeded)
    (var-set current-allocated-time-slots updated-allocation)
    (ok true)))

;; =============================
;; Operations Interface (Public)
;; =============================

;; List time slots for lease
(define-public (list-available-time-slots (quantity uint) (rate uint))
  (let (
    (user-holdings (default-to u0 (map-get? user-time-slot-holdings tx-sender)))
    (currently-listed (get quantity (default-to {quantity: u0, rate: u0} 
                                     (map-get? time-slots-listing {owner: tx-sender}))))
    (new-listing-total (+ quantity currently-listed))
  )
    ;; Validate input parameters
    (asserts! (> quantity u0) error-invalid-time-period)
    (asserts! (> rate u0) error-invalid-cost)

    ;; Ensure user has sufficient time slots
    (asserts! (>= user-holdings new-listing-total) error-insufficient-time-slots)

    ;; Update global allocation tracking
    (try! (adjust-global-time-slot-allocation (to-int quantity)))

    ;; Update marketplace listing
    (map-set time-slots-listing {owner: tx-sender} {quantity: new-listing-total, rate: rate})

    (ok true)))

;; Remove time slots from lease marketplace
(define-public (delist-time-slots (quantity uint))
  (let (
    (currently-listed (get quantity (default-to {quantity: u0, rate: u0} 
                                     (map-get? time-slots-listing {owner: tx-sender}))))
  )
    ;; Ensure user has listed enough time slots
    (asserts! (>= currently-listed quantity) error-insufficient-time-slots)

    ;; Update global allocation tracking
    (try! (adjust-global-time-slot-allocation (to-int (- quantity))))

    ;; Update marketplace listing
    (map-set time-slots-listing {owner: tx-sender} 
             {quantity: (- currently-listed quantity), 
              rate: (get rate (default-to {quantity: u0, rate: u0} 
                              (map-get? time-slots-listing {owner: tx-sender})))})

    (ok true)))

;; Book time slots from another user
(define-public (book-time-slots-from-user (provider principal) (quantity uint))
  (let (
    (listing-details (default-to {quantity: u0, rate: u0} 
                      (map-get? time-slots-listing {owner: provider})))
    (booking-cost (* quantity (get rate listing-details)))
    (service-fee (determine-service-fee booking-cost))
    (total-transaction-cost (+ booking-cost service-fee))
    (provider-holdings (default-to u0 (map-get? user-time-slot-holdings provider)))
    (booker-balance (default-to u0 (map-get? user-microSTX-holdings tx-sender)))
    (provider-balance (default-to u0 (map-get? user-microSTX-holdings provider)))
    (admin-balance (default-to u0 (map-get? user-microSTX-holdings admin-account)))
  )
    ;; Ensure transaction is not self-directed
    (asserts! (not (is-eq tx-sender provider)) error-self-transaction)

    ;; Validate input parameters
    (asserts! (> quantity u0) error-invalid-time-period)

    ;; Check availability and user funds
    (asserts! (>= (get quantity listing-details) quantity) error-insufficient-time-slots)
    (asserts! (>= provider-holdings quantity) error-insufficient-time-slots)
    (asserts! (>= booker-balance total-transaction-cost) error-insufficient-time-slots)

    ;; Update provider's time slot holdings and listing
    (map-set user-time-slot-holdings provider (- provider-holdings quantity))
    (map-set time-slots-listing {owner: provider} 
             {quantity: (- (get quantity listing-details) quantity), 
              rate: (get rate listing-details)})

    ;; Update transaction financials
    (map-set user-microSTX-holdings tx-sender (- booker-balance total-transaction-cost))
    (map-set user-time-slot-holdings tx-sender 
             (+ (default-to u0 (map-get? user-time-slot-holdings tx-sender)) quantity))

    ;; Distribute payments to provider and platform
    (map-set user-microSTX-holdings provider (+ provider-balance booking-cost))
    (map-set user-microSTX-holdings admin-account (+ admin-balance service-fee))

    (ok true)))

;; Cancel reservation and get partial refund
(define-public (cancel-time-slot-reservation (quantity uint))
  (let (
    (user-reservations (default-to u0 (map-get? user-time-slot-holdings tx-sender)))
    (refund-amount (determine-refundable-amount quantity))
    (admin-balance (default-to u0 (map-get? user-microSTX-holdings admin-account)))
  )
    ;; Validate input parameter
    (asserts! (> quantity u0) error-invalid-time-period)

    ;; Check if user has sufficient reservations
    (asserts! (>= user-reservations quantity) error-insufficient-time-slots)

    ;; Ensure platform has enough funds for refund
    (asserts! (>= admin-balance refund-amount) error-refund-processing-failed)

    ;; Update user's time slot holdings
    (map-set user-time-slot-holdings tx-sender (- user-reservations quantity))

    ;; Process refund
    (map-set user-microSTX-holdings tx-sender (+ 
      (default-to u0 (map-get? user-microSTX-holdings tx-sender)) 
      refund-amount))

    ;; Update platform balance
    (map-set user-microSTX-holdings admin-account (- admin-balance refund-amount))

    (ok true)))

;; Transfer time slot reservations between users (duplicate function intentionally kept for code example)
(define-public (transfer-time-slot-allocation (recipient principal) (quantity uint))
  (let (
    (sender-holdings (default-to u0 (map-get? user-time-slot-holdings tx-sender)))
    (recipient-holdings (default-to u0 (map-get? user-time-slot-holdings recipient)))
    (recipient-updated-holdings (+ recipient-holdings quantity))
  )
    ;; Ensure transaction is not self-directed
    (asserts! (not (is-eq tx-sender recipient)) error-self-transaction)

    ;; Validate input parameter
    (asserts! (> quantity u0) error-invalid-time-period)

    ;; Check if sender has sufficient time slots
    (asserts! (>= sender-holdings quantity) error-insufficient-time-slots)

    ;; Ensure recipient won't exceed limit
    (asserts! (<= recipient-updated-holdings (var-get user-time-slot-limit)) error-allocation-exceeded)

    ;; Process transfer
    (map-set user-time-slot-holdings tx-sender (- sender-holdings quantity))
    (map-set user-time-slot-holdings recipient recipient-updated-holdings)

    (ok true)))

;; Share time slot allocations with another user
;; This allows members to share their unused time allocations
;; @param recipient: the account to receive time slots
;; @param quantity: the number of time slots to share
(define-public (share-time-slot-allocation (recipient principal) (quantity uint))
  (let (
    (sender-holdings (default-to u0 (map-get? user-time-slot-holdings tx-sender)))
    (recipient-holdings (default-to u0 (map-get? user-time-slot-holdings recipient)))
    (recipient-updated-holdings (+ recipient-holdings quantity))
  )
    ;; Ensure transaction is not self-directed
    (asserts! (not (is-eq tx-sender recipient)) error-self-transaction)

    ;; Validate input parameter
    (asserts! (> quantity u0) error-invalid-time-period)

    ;; Check if sender has sufficient time slots
    (asserts! (>= sender-holdings quantity) error-insufficient-time-slots)

    ;; Ensure recipient won't exceed limit
    (asserts! (<= recipient-updated-holdings (var-get user-time-slot-limit)) error-allocation-exceeded)

    ;; Update sender's holdings
    (map-set user-time-slot-holdings tx-sender (- sender-holdings quantity))

    ;; Update recipient's holdings
    (map-set user-time-slot-holdings recipient recipient-updated-holdings)

    (ok true)))

;; Buy time slots directly from platform
(define-public (acquire-time-slots (quantity uint))
  (let (
    (total-cost (* quantity (var-get time-slot-cost)))
    (buyer-balance (default-to u0 (map-get? user-microSTX-holdings tx-sender)))
    (buyer-holdings (default-to u0 (map-get? user-time-slot-holdings tx-sender)))
    (updated-holdings (+ buyer-holdings quantity))
  )
    ;; Validate input and state
    (asserts! (> quantity u0) error-invalid-time-period)
    (asserts! (>= buyer-balance total-cost) error-insufficient-time-slots)
    (asserts! (<= updated-holdings (var-get user-time-slot-limit)) error-allocation-exceeded)

    ;; Update buyer's microSTX balance
    (map-set user-microSTX-holdings tx-sender (- buyer-balance total-cost))

    ;; Update buyer's time slot holdings
    (map-set user-time-slot-holdings tx-sender updated-holdings)

    ;; Update platform admin's microSTX balance
    (map-set user-microSTX-holdings admin-account 
             (+ (default-to u0 (map-get? user-microSTX-holdings admin-account)) total-cost))

    (ok true)))

;; Give time slots to another member
(define-public (gift-time-slots (recipient principal) (quantity uint))
  (let (
    (sender-holdings (default-to u0 (map-get? user-time-slot-holdings tx-sender)))
    (recipient-holdings (default-to u0 (map-get? user-time-slot-holdings recipient)))
    (updated-recipient-holdings (+ recipient-holdings quantity))
  )
    ;; Validate input and state
    (asserts! (> quantity u0) error-invalid-time-period)
    (asserts! (not (is-eq tx-sender recipient)) error-self-transaction)
    (asserts! (>= sender-holdings quantity) error-insufficient-time-slots)
    (asserts! (<= updated-recipient-holdings (var-get user-time-slot-limit)) error-allocation-exceeded)

    ;; Update sender's time slot holdings
    (map-set user-time-slot-holdings tx-sender (- sender-holdings quantity))

    ;; Update recipient's time slot holdings
    (map-set user-time-slot-holdings recipient updated-recipient-holdings)

    (ok true)))

;; =============================
;; Administrative Functions
;; =============================

;; Update system configuration parameters (admin only)
(define-public (update-system-parameters 
                (new-cost (optional uint))
                (new-fee-percentage (optional uint))
                (new-return-percentage (optional uint))
                (new-user-limit (optional uint))
                (new-global-capacity (optional uint)))
  (begin
    ;; Only platform admin can modify parameters
    (asserts! (is-eq tx-sender admin-account) error-unauthorized)

    ;; Update time slot cost if provided
    (if (is-some new-cost)
        (begin
          (asserts! (> (unwrap-panic new-cost) u0) error-invalid-cost)
          (var-set time-slot-cost (unwrap-panic new-cost)))
        true)

    ;; Update platform fee percentage if provided
    (if (is-some new-fee-percentage)
        (begin
          (asserts! (< (unwrap-panic new-fee-percentage) u100) error-invalid-percentage)
          (var-set platform-fee-percentage (unwrap-panic new-fee-percentage)))
        true)

    ;; Update cancellation return percentage if provided
    (if (is-some new-return-percentage)
        (begin
          (asserts! (<= (unwrap-panic new-return-percentage) u100) error-invalid-percentage)
          (var-set cancellation-return-percentage (unwrap-panic new-return-percentage)))
        true)

    ;; Update user time slot limit if provided
    (if (is-some new-user-limit)
        (begin
          (asserts! (> (unwrap-panic new-user-limit) u0) error-invalid-allocation-limit)
          (var-set user-time-slot-limit (unwrap-panic new-user-limit)))
        true)

    ;; Update global capacity if provided
    (if (is-some new-global-capacity)
        (begin
          (asserts! (>= (unwrap-panic new-global-capacity) (var-get current-allocated-time-slots)) 
                    error-invalid-allocation-limit)
          (var-set global-time-slot-capacity (unwrap-panic new-global-capacity)))
        true)

    (ok true)))

;; Extract microSTX from platform account
(define-public (extract-microSTX-balance (amount uint))
  (let (
    (user-balance (default-to u0 (map-get? user-microSTX-holdings tx-sender)))
  )
    ;; Validate input and state
    (asserts! (> amount u0) error-invalid-cost)
    (asserts! (>= user-balance amount) error-insufficient-time-slots)

    ;; Update user's microSTX balance
    (map-set user-microSTX-holdings tx-sender (- user-balance amount))

    ;; Execute STX transfer
    (as-contract 
      (try! (stx-transfer? amount tx-sender tx-sender))
    )

    ;; Return success response
    (ok true)))

;; Emergency global refund (admin only safety function)
(define-public (emergency-global-refund)
  (let (
    (admin-balance (default-to u0 (map-get? user-microSTX-holdings admin-account)))
    (total-allocated (var-get current-allocated-time-slots))
    (total-refund-amount (* total-allocated (var-get time-slot-cost)))
  )
    ;; Only platform admin can initiate emergency refund
    (asserts! (is-eq tx-sender admin-account) error-unauthorized)

    ;; Ensure admin account has sufficient funds
    (asserts! (>= admin-balance total-refund-amount) error-refund-processing-failed)

    ;; Reset global allocation tracking
    (var-set current-allocated-time-slots u0)

    ;; Update admin's microSTX balance
    (map-set user-microSTX-holdings admin-account (- admin-balance total-refund-amount))

    ;; Return success - individual refunds would be processed separately
    ;; through a multi-step process or event monitoring system
    (ok true)))

