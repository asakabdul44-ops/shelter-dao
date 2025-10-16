;; ShelterDAO - Aid Distribution Contract
;; This contract manages the distribution of aid tokens to registered beneficiaries
;; Handles beneficiary registration, aid allocation, and claiming mechanisms

;; =============================================================================
;; CONSTANTS AND ERRORS
;; =============================================================================

;; Error codes
(define-constant ERR_UNAUTHORIZED (err u200))
(define-constant ERR_BENEFICIARY_NOT_FOUND (err u201))
(define-constant ERR_BENEFICIARY_ALREADY_EXISTS (err u202))
(define-constant ERR_INVALID_AMOUNT (err u203))
(define-constant ERR_DAILY_LIMIT_EXCEEDED (err u204))
(define-constant ERR_WEEKLY_LIMIT_EXCEEDED (err u205))
(define-constant ERR_INSUFFICIENT_ALLOCATION (err u206))
(define-constant ERR_NOT_INITIALIZED (err u207))
(define-constant ERR_ALREADY_INITIALIZED (err u208))
(define-constant ERR_INVALID_TOKEN_TYPE (err u209))
(define-constant ERR_DISTRIBUTION_PAUSED (err u210))

;; Token type constants (matching shelter-tokens contract)
(define-constant FOOD_TOKEN u1)
(define-constant SHELTER_TOKEN u2)

;; Distribution limits (per day/week)
(define-constant DAILY_FOOD_LIMIT u3)
(define-constant DAILY_SHELTER_LIMIT u1)
(define-constant WEEKLY_FOOD_LIMIT u21)
(define-constant WEEKLY_SHELTER_LIMIT u7)

;; Time constants (in blocks)
(define-constant BLOCKS_PER_DAY u144)  ;; Approximately 24 hours
(define-constant BLOCKS_PER_WEEK u1008) ;; Approximately 7 days

;; =============================================================================
;; DATA VARIABLES
;; =============================================================================

;; Contract owner/admin
(define-data-var contract-owner principal tx-sender)

;; Contract initialization state
(define-data-var contract-initialized bool false)

;; Distribution pause state
(define-data-var distribution-paused bool false)

;; Authorized distributors list
(define-data-var authorized-distributors (list 20 principal) (list))

;; Total beneficiaries count
(define-data-var total-beneficiaries uint u0)

;; Distribution statistics
(define-data-var total-food-distributed uint u0)
(define-data-var total-shelter-distributed uint u0)

;; Current distribution limits (can be updated by admin)
(define-data-var current-daily-food-limit uint DAILY_FOOD_LIMIT)
(define-data-var current-daily-shelter-limit uint DAILY_SHELTER_LIMIT)
(define-data-var current-weekly-food-limit uint WEEKLY_FOOD_LIMIT)
(define-data-var current-weekly-shelter-limit uint WEEKLY_SHELTER_LIMIT)

;; =============================================================================
;; DATA MAPS
;; =============================================================================

;; Beneficiary registry
(define-map beneficiaries
  { beneficiary: principal }
  { 
    name: (string-ascii 64),
    registration-date: uint,
    status: (string-ascii 16),
    total-food-received: uint,
    total-shelter-received: uint,
    last-claim-block: uint,
    weekly-reset-block: uint
  }
)

;; Daily claim tracking
(define-map daily-claims
  { beneficiary: principal, day-block: uint }
  { food-claimed: uint, shelter-claimed: uint }
)

;; Weekly claim tracking
(define-map weekly-claims
  { beneficiary: principal, week-block: uint }
  { food-claimed: uint, shelter-claimed: uint }
)

;; Pending allocations (tokens allocated but not yet claimed)
(define-map pending-allocations
  { beneficiary: principal, token-type: uint }
  { amount: uint, allocated-block: uint, allocated-by: principal }
)

;; Distribution history
(define-map distribution-history
  { distribution-id: uint }
  { 
    beneficiary: principal,
    token-type: uint,
    amount: uint,
    distributor: principal,
    block-height: uint,
    action: (string-ascii 16)
  }
)

;; Distribution counter
(define-data-var distribution-counter uint u0)

;; Emergency contacts for beneficiaries
(define-map emergency-contacts
  { beneficiary: principal }
  { contact: (string-ascii 128), phone: (string-ascii 16) }
)

;; =============================================================================
;; PRIVATE FUNCTIONS
;; =============================================================================

;; Check if caller is contract owner
(define-private (is-contract-owner (caller principal))
  (is-eq caller (var-get contract-owner))
)

;; Check if caller is authorized distributor
(define-private (is-authorized-distributor (caller principal))
  (or 
    (is-contract-owner caller)
    (is-some (index-of (var-get authorized-distributors) caller))
  )
)

;; Check if beneficiary exists
(define-private (beneficiary-exists (beneficiary principal))
  (is-some (map-get? beneficiaries { beneficiary: beneficiary }))
)

;; Get current day block (rounded)
(define-private (get-current-day-block)
  (/ stacks-block-height BLOCKS_PER_DAY)
)

;; Get current week block (rounded)
(define-private (get-current-week-block)
  (/ stacks-block-height BLOCKS_PER_WEEK)
)

;; Get daily claims for beneficiary
(define-private (get-daily-claims-internal (beneficiary principal))
  (let ((day-block (get-current-day-block)))
    (default-to 
      { food-claimed: u0, shelter-claimed: u0 }
      (map-get? daily-claims { beneficiary: beneficiary, day-block: day-block })
    )
  )
)

;; Get weekly claims for beneficiary
(define-private (get-weekly-claims-internal (beneficiary principal))
  (let ((week-block (get-current-week-block)))
    (default-to 
      { food-claimed: u0, shelter-claimed: u0 }
      (map-get? weekly-claims { beneficiary: beneficiary, week-block: week-block })
    )
  )
)

;; Update daily claims
(define-private (update-daily-claims (beneficiary principal) (token-type uint) (amount uint))
  (let (
    (day-block (get-current-day-block))
    (current-claims (get-daily-claims-internal beneficiary))
  )
    (if (is-eq token-type FOOD_TOKEN)
      (map-set daily-claims
        { beneficiary: beneficiary, day-block: day-block }
        { food-claimed: (+ (get food-claimed current-claims) amount), 
          shelter-claimed: (get shelter-claimed current-claims) }
      )
      (map-set daily-claims
        { beneficiary: beneficiary, day-block: day-block }
        { food-claimed: (get food-claimed current-claims), 
          shelter-claimed: (+ (get shelter-claimed current-claims) amount) }
      )
    )
  )
)

;; Update weekly claims
(define-private (update-weekly-claims (beneficiary principal) (token-type uint) (amount uint))
  (let (
    (week-block (get-current-week-block))
    (current-claims (get-weekly-claims-internal beneficiary))
  )
    (if (is-eq token-type FOOD_TOKEN)
      (map-set weekly-claims
        { beneficiary: beneficiary, week-block: week-block }
        { food-claimed: (+ (get food-claimed current-claims) amount), 
          shelter-claimed: (get shelter-claimed current-claims) }
      )
      (map-set weekly-claims
        { beneficiary: beneficiary, week-block: week-block }
        { food-claimed: (get food-claimed current-claims), 
          shelter-claimed: (+ (get shelter-claimed current-claims) amount) }
      )
    )
  )
)

;; Record distribution in history
(define-private (record-distribution (beneficiary principal) (token-type uint) (amount uint) (action (string-ascii 16)))
  (let ((dist-id (+ (var-get distribution-counter) u1)))
    (var-set distribution-counter dist-id)
    (map-set distribution-history
      { distribution-id: dist-id }
      { 
        beneficiary: beneficiary,
        token-type: token-type,
        amount: amount,
        distributor: tx-sender,
        block-height: stacks-block-height,
        action: action
      }
    )
    (ok dist-id)
  )
)

;; =============================================================================
;; PUBLIC FUNCTIONS - INITIALIZATION
;; =============================================================================

;; Initialize the contract
(define-public (initialize-contract)
  (begin
    (asserts! (is-contract-owner tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (var-get contract-initialized)) ERR_ALREADY_INITIALIZED)
    
    ;; Mark as initialized
    (var-set contract-initialized true)
    (ok true)
  )
)

;; =============================================================================
;; PUBLIC FUNCTIONS - ADMIN
;; =============================================================================

;; Add authorized distributor
(define-public (add-distributor (distributor principal))
  (begin
    (asserts! (is-contract-owner tx-sender) ERR_UNAUTHORIZED)
    (asserts! (var-get contract-initialized) ERR_NOT_INITIALIZED)
    (let ((current-distributors (var-get authorized-distributors)))
      (asserts! (is-none (index-of current-distributors distributor)) (err u211))
      (var-set authorized-distributors (unwrap! (as-max-len? (append current-distributors distributor) u20) (err u212)))
      (ok true)
    )
  )
)

;; Reset distributor list (admin can re-add valid ones)
(define-public (reset-distributors)
  (begin
    (asserts! (is-contract-owner tx-sender) ERR_UNAUTHORIZED)
    (var-set authorized-distributors (list))
    (ok true)
  )
)

;; Update distribution limits
(define-public (set-distribution-limits (daily-food uint) (daily-shelter uint) (weekly-food uint) (weekly-shelter uint))
  (begin
    (asserts! (is-contract-owner tx-sender) ERR_UNAUTHORIZED)
    (asserts! (var-get contract-initialized) ERR_NOT_INITIALIZED)
    
    (var-set current-daily-food-limit daily-food)
    (var-set current-daily-shelter-limit daily-shelter)
    (var-set current-weekly-food-limit weekly-food)
    (var-set current-weekly-shelter-limit weekly-shelter)
    (ok true)
  )
)

;; Toggle distribution pause
(define-public (toggle-distribution-pause)
  (begin
    (asserts! (is-contract-owner tx-sender) ERR_UNAUTHORIZED)
    (var-set distribution-paused (not (var-get distribution-paused)))
    (ok (var-get distribution-paused))
  )
)

;; =============================================================================
;; PUBLIC FUNCTIONS - BENEFICIARY MANAGEMENT
;; =============================================================================

;; Register new beneficiary
(define-public (register-beneficiary (beneficiary principal) (name (string-ascii 64)))
  (begin
    (asserts! (var-get contract-initialized) ERR_NOT_INITIALIZED)
    (asserts! (is-authorized-distributor tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (beneficiary-exists beneficiary)) ERR_BENEFICIARY_ALREADY_EXISTS)
    
    ;; Register beneficiary
    (map-set beneficiaries
      { beneficiary: beneficiary }
      {
        name: name,
        registration-date: stacks-block-height,
        status: "active",
        total-food-received: u0,
        total-shelter-received: u0,
        last-claim-block: u0,
        weekly-reset-block: (get-current-week-block)
      }
    )
    
    ;; Update total count
    (var-set total-beneficiaries (+ (var-get total-beneficiaries) u1))
    
    (ok true)
  )
)

;; Update beneficiary status
(define-public (update-beneficiary-status (beneficiary principal) (status (string-ascii 16)))
  (begin
    (asserts! (var-get contract-initialized) ERR_NOT_INITIALIZED)
    (asserts! (is-authorized-distributor tx-sender) ERR_UNAUTHORIZED)
    (asserts! (beneficiary-exists beneficiary) ERR_BENEFICIARY_NOT_FOUND)
    
    (let ((beneficiary-data (unwrap! (map-get? beneficiaries { beneficiary: beneficiary }) ERR_BENEFICIARY_NOT_FOUND)))
      (map-set beneficiaries
        { beneficiary: beneficiary }
        (merge beneficiary-data { status: status })
      )
      (ok true)
    )
  )
)

;; =============================================================================
;; PUBLIC FUNCTIONS - AID DISTRIBUTION
;; =============================================================================

;; Allocate aid tokens to beneficiary
(define-public (allocate-aid (beneficiary principal) (token-type uint) (amount uint))
  (begin
    (asserts! (var-get contract-initialized) ERR_NOT_INITIALIZED)
    (asserts! (not (var-get distribution-paused)) ERR_DISTRIBUTION_PAUSED)
    (asserts! (is-authorized-distributor tx-sender) ERR_UNAUTHORIZED)
    (asserts! (beneficiary-exists beneficiary) ERR_BENEFICIARY_NOT_FOUND)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (or (is-eq token-type FOOD_TOKEN) (is-eq token-type SHELTER_TOKEN)) ERR_INVALID_TOKEN_TYPE)
    
    ;; Set pending allocation
    (map-set pending-allocations
      { beneficiary: beneficiary, token-type: token-type }
      { amount: amount, allocated-block: stacks-block-height, allocated-by: tx-sender }
    )
    
    ;; Record distribution
    (unwrap! (record-distribution beneficiary token-type amount "allocated") (err u213))
    
    (ok amount)
  )
)

;; Claim allocated aid tokens
(define-public (claim-aid (token-type uint) (amount uint))
  (begin
    (asserts! (var-get contract-initialized) ERR_NOT_INITIALIZED)
    (asserts! (not (var-get distribution-paused)) ERR_DISTRIBUTION_PAUSED)
    (asserts! (beneficiary-exists tx-sender) ERR_BENEFICIARY_NOT_FOUND)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (or (is-eq token-type FOOD_TOKEN) (is-eq token-type SHELTER_TOKEN)) ERR_INVALID_TOKEN_TYPE)
    
    ;; Check pending allocation
    (let ((allocation (map-get? pending-allocations { beneficiary: tx-sender, token-type: token-type })))
      (asserts! (is-some allocation) ERR_INSUFFICIENT_ALLOCATION)
      (let ((allocated-amount (get amount (unwrap! allocation ERR_INSUFFICIENT_ALLOCATION))))
        (asserts! (<= amount allocated-amount) ERR_INSUFFICIENT_ALLOCATION)
        
        ;; Check daily and weekly limits
        (let (
          (current-daily-claims (get-daily-claims-internal tx-sender))
          (current-weekly-claims (get-weekly-claims-internal tx-sender))
        )
          (if (is-eq token-type FOOD_TOKEN)
            (begin
              (asserts! (<= (+ (get food-claimed current-daily-claims) amount) (var-get current-daily-food-limit)) ERR_DAILY_LIMIT_EXCEEDED)
              (asserts! (<= (+ (get food-claimed current-weekly-claims) amount) (var-get current-weekly-food-limit)) ERR_WEEKLY_LIMIT_EXCEEDED)
            )
            (begin
              (asserts! (<= (+ (get shelter-claimed current-daily-claims) amount) (var-get current-daily-shelter-limit)) ERR_DAILY_LIMIT_EXCEEDED)
              (asserts! (<= (+ (get shelter-claimed current-weekly-claims) amount) (var-get current-weekly-shelter-limit)) ERR_WEEKLY_LIMIT_EXCEEDED)
            )
          )
        )
        
        ;; Update claims tracking
        (update-daily-claims tx-sender token-type amount)
        (update-weekly-claims tx-sender token-type amount)
        
        ;; Update beneficiary totals
        (let ((beneficiary-data (unwrap! (map-get? beneficiaries { beneficiary: tx-sender }) ERR_BENEFICIARY_NOT_FOUND)))
          (if (is-eq token-type FOOD_TOKEN)
            (begin
              (map-set beneficiaries
                { beneficiary: tx-sender }
                (merge beneficiary-data { 
                  total-food-received: (+ (get total-food-received beneficiary-data) amount),
                  last-claim-block: stacks-block-height
                })
              )
              (var-set total-food-distributed (+ (var-get total-food-distributed) amount))
            )
            (begin
              (map-set beneficiaries
                { beneficiary: tx-sender }
                (merge beneficiary-data { 
                  total-shelter-received: (+ (get total-shelter-received beneficiary-data) amount),
                  last-claim-block: stacks-block-height
                })
              )
              (var-set total-shelter-distributed (+ (var-get total-shelter-distributed) amount))
            )
          )
        )
        
        ;; Update pending allocation
        (if (is-eq amount allocated-amount)
          (map-delete pending-allocations { beneficiary: tx-sender, token-type: token-type })
          (map-set pending-allocations
            { beneficiary: tx-sender, token-type: token-type }
            (merge (unwrap! allocation ERR_INSUFFICIENT_ALLOCATION) { amount: (- allocated-amount amount) })
          )
        )
        
        ;; Record claim
        (unwrap! (record-distribution tx-sender token-type amount "claimed") (err u213))
        
        (ok amount)
      )
    )
  )
)

;; =============================================================================
;; PUBLIC FUNCTIONS - READ-ONLY
;; =============================================================================

;; Get beneficiary information
(define-read-only (get-beneficiary-info (beneficiary principal))
  (map-get? beneficiaries { beneficiary: beneficiary })
)

;; Get daily claims for beneficiary
(define-read-only (get-daily-claims (beneficiary principal))
  (ok (get-daily-claims-internal beneficiary))
)

;; Get weekly claims for beneficiary
(define-read-only (get-weekly-claims (beneficiary principal))
  (ok (get-weekly-claims-internal beneficiary))
)

;; Get pending allocation
(define-read-only (get-pending-allocation (beneficiary principal) (token-type uint))
  (map-get? pending-allocations { beneficiary: beneficiary, token-type: token-type })
)

;; Get distribution statistics
(define-read-only (get-distribution-stats)
  (ok {
    total-beneficiaries: (var-get total-beneficiaries),
    total-food-distributed: (var-get total-food-distributed),
    total-shelter-distributed: (var-get total-shelter-distributed)
  })
)

;; Get current distribution limits
(define-read-only (get-distribution-limits)
  (ok {
    daily-food: (var-get current-daily-food-limit),
    daily-shelter: (var-get current-daily-shelter-limit),
    weekly-food: (var-get current-weekly-food-limit),
    weekly-shelter: (var-get current-weekly-shelter-limit)
  })
)

;; Get distribution history
(define-read-only (get-distribution-history (distribution-id uint))
  (map-get? distribution-history { distribution-id: distribution-id })
)

;; Check if contract is initialized
(define-read-only (is-contract-initialized)
  (ok (var-get contract-initialized))
)

;; Check if distribution is paused
(define-read-only (is-distribution-paused)
  (ok (var-get distribution-paused))
)

;; title: aid-distribution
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

