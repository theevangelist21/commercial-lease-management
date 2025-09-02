;; Commercial Lease Management Smart Contract
;; Manages business property rentals with lease terms automation, rent escalation tracking, 
;; maintenance coordination, and tenant communication

;; constants
(define-constant ERR-NOT-AUTHORIZED u100)
(define-constant ERR-LEASE-NOT-FOUND u101)
(define-constant ERR-LEASE-ALREADY-EXISTS u102)
(define-constant ERR-INVALID-AMOUNT u103)
(define-constant ERR-LEASE-EXPIRED u104)
(define-constant ERR-PAYMENT-ALREADY-MADE u105)
(define-constant ERR-MAINTENANCE-NOT-FOUND u106)
(define-constant ERR-INVALID-STATUS u107)

;; data maps and vars
;; Track lease agreements
(define-map leases
  { lease-id: uint }
  {
    landlord: principal,
    tenant: principal,
    property-address: (string-ascii 200),
    monthly-rent: uint,
    security-deposit: uint,
    lease-start: uint,
    lease-end: uint,
    escalation-rate: uint, ;; percentage per year (100 = 1%)
    status: (string-ascii 20) ;; "active", "terminated", "expired"
  }
)

;; Track rent payments
(define-map rent-payments
  { lease-id: uint, period: uint } ;; period is block-height representation of month/year
  {
    amount-paid: uint,
    payment-date: uint,
    is-paid: bool
  }
)

;; Track maintenance requests
(define-map maintenance-requests
  { request-id: uint }
  {
    lease-id: uint,
    tenant: principal,
    description: (string-ascii 500),
    priority: (string-ascii 10), ;; "low", "medium", "high", "urgent"
    status: (string-ascii 20), ;; "pending", "in-progress", "completed"
    created-at: uint,
    cost: uint
  }
)

;; Track tenant communications
(define-map communications
  { message-id: uint }
  {
    lease-id: uint,
    sender: principal,
    message: (string-ascii 1000),
    timestamp: uint,
    message-type: (string-ascii 20) ;; "notice", "complaint", "general"
  }
)

;; Counter variables
(define-data-var lease-counter uint u0)
(define-data-var maintenance-counter uint u0)
(define-data-var message-counter uint u0)

;; Contract owner (for administrative functions)
(define-data-var contract-owner principal tx-sender)

;; private functions
(define-private (is-lease-active (lease-id uint))
  (let ((lease-data (unwrap! (map-get? leases { lease-id: lease-id }) false)))
    (and 
      (is-eq (get status lease-data) "active")
      (< stacks-block-height (get lease-end lease-data))
    )
  )
)

(define-private (calculate-escalated-rent (lease-id uint) (current-period uint))
  (let (
    (lease-data (unwrap! (map-get? leases { lease-id: lease-id }) u0))
    (base-rent (get monthly-rent lease-data))
    (escalation-rate (get escalation-rate lease-data))
    (lease-start (get lease-start lease-data))
    (years-elapsed (/ (- current-period lease-start) u52560)) ;; approximate blocks per year
  )
    (+ base-rent (/ (* base-rent (* years-elapsed escalation-rate)) u10000))
  )
)

(define-private (is-authorized-for-lease (lease-id uint) (user principal))
  (let ((lease-data (unwrap! (map-get? leases { lease-id: lease-id }) false)))
    (or 
      (is-eq user (get landlord lease-data))
      (is-eq user (get tenant lease-data))
      (is-eq user (var-get contract-owner))
    )
  )
)

;; public functions

;; Create a new lease agreement
(define-public (create-lease 
  (tenant principal)
  (property-address (string-ascii 200))
  (monthly-rent uint)
  (security-deposit uint)
  (lease-duration uint)
  (escalation-rate uint)
)
  (let (
    (new-lease-id (+ (var-get lease-counter) u1))
    (lease-end (+ stacks-block-height lease-duration))
  )
    (asserts! (> monthly-rent u0) (err ERR-INVALID-AMOUNT))
    (asserts! (> lease-duration u0) (err ERR-INVALID-AMOUNT))
    
    ;; Store lease data
    (map-set leases
      { lease-id: new-lease-id }
      {
        landlord: tx-sender,
        tenant: tenant,
        property-address: property-address,
        monthly-rent: monthly-rent,
        security-deposit: security-deposit,
        lease-start: stacks-block-height,
        lease-end: lease-end,
        escalation-rate: escalation-rate,
        status: "active"
      }
    )
    
    ;; Update counter
    (var-set lease-counter new-lease-id)
    
    (ok new-lease-id)
  )
)

;; Make rent payment
(define-public (pay-rent (lease-id uint) (payment-period uint))
  (let (
    (lease-data (unwrap! (map-get? leases { lease-id: lease-id }) (err ERR-LEASE-NOT-FOUND)))
    (current-rent (calculate-escalated-rent lease-id payment-period))
    (existing-payment (map-get? rent-payments { lease-id: lease-id, period: payment-period }))
  )
    (asserts! (is-lease-active lease-id) (err ERR-LEASE-EXPIRED))
    (asserts! (is-eq tx-sender (get tenant lease-data)) (err ERR-NOT-AUTHORIZED))
    (asserts! (is-none existing-payment) (err ERR-PAYMENT-ALREADY-MADE))
    
    ;; Record payment
    (map-set rent-payments
      { lease-id: lease-id, period: payment-period }
      {
        amount-paid: current-rent,
        payment-date: stacks-block-height,
        is-paid: true
      }
    )
    
    (ok current-rent)
  )
)

;; Submit maintenance request
(define-public (submit-maintenance-request 
  (lease-id uint)
  (description (string-ascii 500))
  (priority (string-ascii 10))
)
  (let (
    (new-request-id (+ (var-get maintenance-counter) u1))
    (lease-data (unwrap! (map-get? leases { lease-id: lease-id }) (err ERR-LEASE-NOT-FOUND)))
  )
    (asserts! (is-lease-active lease-id) (err ERR-LEASE-EXPIRED))
    (asserts! (is-eq tx-sender (get tenant lease-data)) (err ERR-NOT-AUTHORIZED))
    
    ;; Store maintenance request
    (map-set maintenance-requests
      { request-id: new-request-id }
      {
        lease-id: lease-id,
        tenant: tx-sender,
        description: description,
        priority: priority,
        status: "pending",
        created-at: stacks-block-height,
        cost: u0
      }
    )
    
    ;; Update counter
    (var-set maintenance-counter new-request-id)
    
    (ok new-request-id)
  )
)

;; Update maintenance request status (landlord only)
(define-public (update-maintenance-status 
  (request-id uint)
  (new-status (string-ascii 20))
  (cost uint)
)
  (let (
    (request-data (unwrap! (map-get? maintenance-requests { request-id: request-id }) (err ERR-MAINTENANCE-NOT-FOUND)))
    (lease-data (unwrap! (map-get? leases { lease-id: (get lease-id request-data) }) (err ERR-LEASE-NOT-FOUND)))
  )
    (asserts! (is-eq tx-sender (get landlord lease-data)) (err ERR-NOT-AUTHORIZED))
    
    ;; Update maintenance request
    (map-set maintenance-requests
      { request-id: request-id }
      (merge request-data {
        status: new-status,
        cost: cost
      })
    )
    
    (ok true)
  )
)

;; Send communication message
(define-public (send-message 
  (lease-id uint)
  (message (string-ascii 1000))
  (message-type (string-ascii 20))
)
  (let (
    (new-message-id (+ (var-get message-counter) u1))
  )
    (asserts! (is-authorized-for-lease lease-id tx-sender) (err ERR-NOT-AUTHORIZED))
    
    ;; Store message
    (map-set communications
      { message-id: new-message-id }
      {
        lease-id: lease-id,
        sender: tx-sender,
        message: message,
        timestamp: stacks-block-height,
        message-type: message-type
      }
    )
    
    ;; Update counter
    (var-set message-counter new-message-id)
    
    (ok new-message-id)
  )
)

;; Terminate lease (landlord only)
(define-public (terminate-lease (lease-id uint))
  (let (
    (lease-data (unwrap! (map-get? leases { lease-id: lease-id }) (err ERR-LEASE-NOT-FOUND)))
  )
    (asserts! (is-eq tx-sender (get landlord lease-data)) (err ERR-NOT-AUTHORIZED))
    (asserts! (is-eq (get status lease-data) "active") (err ERR-INVALID-STATUS))
    
    ;; Update lease status
    (map-set leases
      { lease-id: lease-id }
      (merge lease-data { status: "terminated" })
    )
    
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-lease (lease-id uint))
  (map-get? leases { lease-id: lease-id })
)

(define-read-only (get-rent-payment (lease-id uint) (period uint))
  (map-get? rent-payments { lease-id: lease-id, period: period })
)

(define-read-only (get-maintenance-request (request-id uint))
  (map-get? maintenance-requests { request-id: request-id })
)

(define-read-only (get-message (message-id uint))
  (map-get? communications { message-id: message-id })
)

(define-read-only (get-current-rent (lease-id uint))
  (calculate-escalated-rent lease-id stacks-block-height)
)

(define-read-only (is-rent-paid (lease-id uint) (period uint))
  (default-to false (get is-paid (map-get? rent-payments { lease-id: lease-id, period: period })))
)

