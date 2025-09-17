;; Emergency Response Coordination Contract
;; A blockchain-based disaster relief and resource allocation system

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-EMERGENCY-NOT-FOUND (err u101))
(define-constant ERR-INSUFFICIENT-FUNDS (err u102))
(define-constant ERR-INVALID-AMOUNT (err u103))
(define-constant ERR-EMERGENCY-INACTIVE (err u104))
(define-constant ERR-ALREADY-RESPONDED (err u105))
(define-constant ERR-INVALID-PRIORITY (err u106))
(define-constant ERR-RESOURCE-NOT-FOUND (err u107))
(define-constant ERR-ALLOCATION-FAILED (err u108))

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Emergency status constants
(define-constant STATUS-ACTIVE u1)
(define-constant STATUS-RESOLVED u2)
(define-constant STATUS-CANCELLED u3)

;; Priority levels
(define-constant PRIORITY-LOW u1)
(define-constant PRIORITY-MEDIUM u2)
(define-constant PRIORITY-HIGH u3)
(define-constant PRIORITY-CRITICAL u4)

;; Data variables
(define-data-var next-emergency-id uint u1)
(define-data-var next-resource-id uint u1)
(define-data-var total-donations uint u0)

;; Data maps
(define-map emergencies
  { emergency-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 500),
    location: (string-ascii 100),
    priority: uint,
    status: uint,
    required-funds: uint,
    raised-funds: uint,
    coordinator: principal,
    created-at: uint,
    updated-at: uint
  }
)

(define-map emergency-responders
  { emergency-id: uint, responder: principal }
  {
    response-type: (string-ascii 50),
    resources-committed: uint,
    status: (string-ascii 20),
    responded-at: uint
  }
)

(define-map resource-allocations
  { resource-id: uint }
  {
    emergency-id: uint,
    resource-type: (string-ascii 50),
    quantity: uint,
    unit: (string-ascii 20),
    allocated-by: principal,
    allocated-to: principal,
    status: (string-ascii 20),
    allocated-at: uint
  }
)

(define-map donations
  { donor: principal, emergency-id: uint }
  {
    amount: uint,
    donated-at: uint,
    message: (string-ascii 200)
  }
)

(define-map authorized-coordinators
  { coordinator: principal }
  { authorized: bool, authorized-at: uint }
)

;; Authorization functions
(define-public (authorize-coordinator (coordinator principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (ok (map-set authorized-coordinators
      { coordinator: coordinator }
      { authorized: true, authorized-at: block-height }
    ))
  )
)

(define-public (revoke-coordinator (coordinator principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (ok (map-set authorized-coordinators
      { coordinator: coordinator }
      { authorized: false, authorized-at: block-height }
    ))
  )
)

(define-read-only (is-authorized-coordinator (coordinator principal))
  (default-to false
    (get authorized (map-get? authorized-coordinators { coordinator: coordinator }))
  )
)

;; Emergency management functions
(define-public (create-emergency 
  (title (string-ascii 100))
  (description (string-ascii 500))
  (location (string-ascii 100))
  (priority uint)
  (required-funds uint))
  (let
    (
      (emergency-id (var-get next-emergency-id))
    )
    (asserts! (is-authorized-coordinator tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (and (>= priority PRIORITY-LOW) (<= priority PRIORITY-CRITICAL)) ERR-INVALID-PRIORITY)
    (asserts! (> required-funds u0) ERR-INVALID-AMOUNT)
    
    (map-set emergencies
      { emergency-id: emergency-id }
      {
        title: title,
        description: description,
        location: location,
        priority: priority,
        status: STATUS-ACTIVE,
        required-funds: required-funds,
        raised-funds: u0,
        coordinator: tx-sender,
        created-at: block-height,
        updated-at: block-height
      }
    )
    
    (var-set next-emergency-id (+ emergency-id u1))
    (ok emergency-id)
  )
)

(define-public (update-emergency-status (emergency-id uint) (new-status uint))
  (let
    (
      (emergency (unwrap! (map-get? emergencies { emergency-id: emergency-id }) ERR-EMERGENCY-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get coordinator emergency)) ERR-NOT-AUTHORIZED)
    (asserts! (and (>= new-status STATUS-ACTIVE) (<= new-status STATUS-CANCELLED)) ERR-INVALID-AMOUNT)
    
    (ok (map-set emergencies
      { emergency-id: emergency-id }
      (merge emergency { status: new-status, updated-at: block-height })
    ))
  )
)

;; Donation functions
(define-public (donate-to-emergency (emergency-id uint) (amount uint) (message (string-ascii 200)))
  (let
    (
      (emergency (unwrap! (map-get? emergencies { emergency-id: emergency-id }) ERR-EMERGENCY-NOT-FOUND))
      (current-raised (get raised-funds emergency))
    )
    (asserts! (is-eq (get status emergency) STATUS-ACTIVE) ERR-EMERGENCY-INACTIVE)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    
    ;; Transfer STX to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Update emergency raised funds
    (map-set emergencies
      { emergency-id: emergency-id }
      (merge emergency { raised-funds: (+ current-raised amount), updated-at: block-height })
    )
    
    ;; Record donation
    (map-set donations
      { donor: tx-sender, emergency-id: emergency-id }
      {
        amount: amount,
        donated-at: block-height,
        message: message
      }
    )
    
    ;; Update total donations
    (var-set total-donations (+ (var-get total-donations) amount))
    
    (ok amount)
  )
)

;; Response functions
(define-public (respond-to-emergency 
  (emergency-id uint)
  (response-type (string-ascii 50))
  (resources-committed uint))
  (let
    (
      (emergency (unwrap! (map-get? emergencies { emergency-id: emergency-id }) ERR-EMERGENCY-NOT-FOUND))
      (existing-response (map-get? emergency-responders { emergency-id: emergency-id, responder: tx-sender }))
    )
    (asserts! (is-eq (get status emergency) STATUS-ACTIVE) ERR-EMERGENCY-INACTIVE)
    (asserts! (is-none existing-response) ERR-ALREADY-RESPONDED)
    (asserts! (> resources-committed u0) ERR-INVALID-AMOUNT)
    
    (ok (map-set emergency-responders
      { emergency-id: emergency-id, responder: tx-sender }
      {
        response-type: response-type,
        resources-committed: resources-committed,
        status: "committed",
        responded-at: block-height
      }
    ))
  )
)

;; Resource allocation functions
(define-public (allocate-resource
  (emergency-id uint)
  (resource-type (string-ascii 50))
  (quantity uint)
  (unit (string-ascii 20))
  (allocated-to principal))
  (let
    (
      (emergency (unwrap! (map-get? emergencies { emergency-id: emergency-id }) ERR-EMERGENCY-NOT-FOUND))
      (resource-id (var-get next-resource-id))
    )
    (asserts! (is-eq tx-sender (get coordinator emergency)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status emergency) STATUS-ACTIVE) ERR-EMERGENCY-INACTIVE)
    (asserts! (> quantity u0) ERR-INVALID-AMOUNT)
    
    (map-set resource-allocations
      { resource-id: resource-id }
      {
        emergency-id: emergency-id,
        resource-type: resource-type,
        quantity: quantity,
        unit: unit,
        allocated-by: tx-sender,
        allocated-to: allocated-to,
        status: "allocated",
        allocated-at: block-height
      }
    )
    
    (var-set next-resource-id (+ resource-id u1))
    (ok resource-id)
  )
)

(define-public (confirm-resource-receipt (resource-id uint))
  (let
    (
      (allocation (unwrap! (map-get? resource-allocations { resource-id: resource-id }) ERR-RESOURCE-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get allocated-to allocation)) ERR-NOT-AUTHORIZED)
    
    (ok (map-set resource-allocations
      { resource-id: resource-id }
      (merge allocation { status: "received" })
    ))
  )
)

;; Fund withdrawal function
(define-public (withdraw-funds (emergency-id uint) (amount uint) (recipient principal))
  (let
    (
      (emergency (unwrap! (map-get? emergencies { emergency-id: emergency-id }) ERR-EMERGENCY-NOT-FOUND))
      (contract-balance (stx-get-balance (as-contract tx-sender)))
    )
    (asserts! (is-eq tx-sender (get coordinator emergency)) ERR-NOT-AUTHORIZED)
    (asserts! (>= (get raised-funds emergency) amount) ERR-INSUFFICIENT-FUNDS)
    (asserts! (>= contract-balance amount) ERR-INSUFFICIENT-FUNDS)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    
    ;; Transfer funds
    (try! (as-contract (stx-transfer? amount tx-sender recipient)))
    
    ;; Update emergency raised funds
    (map-set emergencies
      { emergency-id: emergency-id }
      (merge emergency { 
        raised-funds: (- (get raised-funds emergency) amount),
        updated-at: block-height 
      })
    )
    
    (ok amount)
  )
)

;; Read-only functions
(define-read-only (get-emergency (emergency-id uint))
  (map-get? emergencies { emergency-id: emergency-id })
)

(define-read-only (get-emergency-response (emergency-id uint) (responder principal))
  (map-get? emergency-responders { emergency-id: emergency-id, responder: responder })
)

(define-read-only (get-resource-allocation (resource-id uint))
  (map-get? resource-allocations { resource-id: resource-id })
)

(define-read-only (get-donation (donor principal) (emergency-id uint))
  (map-get? donations { donor: donor, emergency-id: emergency-id })
)

(define-read-only (get-contract-balance)
  (stx-get-balance (as-contract tx-sender))
)

(define-read-only (get-total-donations)
  (var-get total-donations)
)

(define-read-only (get-next-emergency-id)
  (var-get next-emergency-id)
)

(define-read-only (get-next-resource-id)
  (var-get next-resource-id)
)

;; Initialize contract by authorizing the deployer as first coordinator
(map-set authorized-coordinators
  { coordinator: CONTRACT-OWNER }
  { authorized: true, authorized-at: block-height }
)