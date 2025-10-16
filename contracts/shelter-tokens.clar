;; ShelterDAO - Shelter Tokens Contract
;; This contract manages the tokenization of food and shelter aid resources
;; Provides fungible token functionality for humanitarian aid distribution

;; =============================================================================
;; CONSTANTS AND ERRORS
;; =============================================================================

;; Error codes
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INSUFFICIENT_BALANCE (err u101))
(define-constant ERR_INVALID_AMOUNT (err u102))
(define-constant ERR_ALREADY_INITIALIZED (err u103))
(define-constant ERR_NOT_INITIALIZED (err u104))
(define-constant ERR_INVALID_TOKEN_TYPE (err u105))
(define-constant ERR_TRANSFER_FAILED (err u106))

;; Token type constants
(define-constant FOOD_TOKEN u1)
(define-constant SHELTER_TOKEN u2)

;; Maximum supply for each token type (10 million tokens)
(define-constant MAX_SUPPLY u10000000)

;; =============================================================================
;; DATA VARIABLES
;; =============================================================================

;; Contract owner/admin
(define-data-var contract-owner principal tx-sender)

;; Contract initialization state
(define-data-var contract-initialized bool false)

;; Total supply tracking for each token type
(define-data-var food-total-supply uint u0)
(define-data-var shelter-total-supply uint u0)

;; Authorized minters (can create new tokens)
(define-data-var authorized-minters (list 10 principal) (list))

;; Authorized distributors (can transfer tokens)
(define-data-var authorized-distributors (list 20 principal) (list))

;; Emergency pause state
(define-data-var contract-paused bool false)

;; =============================================================================
;; DATA MAPS
;; =============================================================================

;; Balance tracking: (principal, token-type) -> balance
(define-map token-balances 
  { holder: principal, token-type: uint } 
  { balance: uint }
)

;; Transfer allowances for approved spending
(define-map token-allowances 
  { owner: principal, spender: principal, token-type: uint } 
  { allowance: uint }
)

;; Token metadata for each type
(define-map token-metadata 
  { token-type: uint }
  { name: (string-ascii 32), symbol: (string-ascii 8), decimals: uint }
)

;; Transaction history tracking
(define-map transaction-history 
  { tx-id: uint }
  { from: principal, to: principal, token-type: uint, amount: uint, block-height: uint }
)

;; Transaction counter
(define-data-var tx-counter uint u0)

;; =============================================================================
;; PRIVATE FUNCTIONS
;; =============================================================================

;; Check if caller is contract owner
(define-private (is-contract-owner (caller principal))
  (is-eq caller (var-get contract-owner))
)

;; Check if caller is authorized minter
(define-private (is-authorized-minter (caller principal))
  (or 
    (is-contract-owner caller)
    (is-some (index-of (var-get authorized-minters) caller))
  )
)

;; Check if caller is authorized distributor
(define-private (is-authorized-distributor (caller principal))
  (or 
    (is-contract-owner caller)
    (is-some (index-of (var-get authorized-distributors) caller))
  )
)

;; Validate token type
(define-private (is-valid-token-type (token-type uint))
  (or (is-eq token-type FOOD_TOKEN) (is-eq token-type SHELTER_TOKEN))
)

;; Get balance for a holder and token type
(define-private (get-balance-internal (holder principal) (token-type uint))
  (default-to u0 (get balance (map-get? token-balances { holder: holder, token-type: token-type })))
)

;; Set balance for a holder and token type
(define-private (set-balance-internal (holder principal) (token-type uint) (new-balance uint))
  (map-set token-balances 
    { holder: holder, token-type: token-type }
    { balance: new-balance }
  )
)

;; Record transaction in history
(define-private (record-transaction (from principal) (to principal) (token-type uint) (amount uint))
  (let ((tx-id (+ (var-get tx-counter) u1)))
    (var-set tx-counter tx-id)
    (map-set transaction-history
      { tx-id: tx-id }
      { from: from, to: to, token-type: token-type, amount: amount, block-height: stacks-block-height }
    )
    (ok tx-id)
  )
)

;; =============================================================================
;; PUBLIC FUNCTIONS - INITIALIZATION
;; =============================================================================

;; Initialize the contract with token metadata
(define-public (initialize-contract)
  (begin
    (asserts! (is-contract-owner tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (var-get contract-initialized)) ERR_ALREADY_INITIALIZED)
    
    ;; Set up token metadata
    (map-set token-metadata { token-type: FOOD_TOKEN } 
      { name: "ShelterDAO Food Token", symbol: "FOOD", decimals: u0 })
    (map-set token-metadata { token-type: SHELTER_TOKEN } 
      { name: "ShelterDAO Shelter Token", symbol: "SHELTER", decimals: u0 })
    
    ;; Mark as initialized
    (var-set contract-initialized true)
    (ok true)
  )
)

;; =============================================================================
;; PUBLIC FUNCTIONS - ADMIN
;; =============================================================================

;; Add authorized minter
(define-public (add-minter (minter principal))
  (begin
    (asserts! (is-contract-owner tx-sender) ERR_UNAUTHORIZED)
    (asserts! (var-get contract-initialized) ERR_NOT_INITIALIZED)
    (let ((current-minters (var-get authorized-minters)))
      (asserts! (is-none (index-of current-minters minter)) (err u107))
      (var-set authorized-minters (unwrap! (as-max-len? (append current-minters minter) u10) (err u108)))
      (ok true)
    )
  )
)

;; Add authorized distributor
(define-public (add-distributor (distributor principal))
  (begin
    (asserts! (is-contract-owner tx-sender) ERR_UNAUTHORIZED)
    (asserts! (var-get contract-initialized) ERR_NOT_INITIALIZED)
    (let ((current-distributors (var-get authorized-distributors)))
      (asserts! (is-none (index-of current-distributors distributor)) (err u109))
      (var-set authorized-distributors (unwrap! (as-max-len? (append current-distributors distributor) u20) (err u110)))
      (ok true)
    )
  )
)

;; Emergency pause/unpause
(define-public (toggle-pause)
  (begin
    (asserts! (is-contract-owner tx-sender) ERR_UNAUTHORIZED)
    (var-set contract-paused (not (var-get contract-paused)))
    (ok (var-get contract-paused))
  )
)

;; =============================================================================
;; PUBLIC FUNCTIONS - TOKEN OPERATIONS
;; =============================================================================

;; Mint new tokens (admin/minter only)
(define-public (mint-tokens (to principal) (token-type uint) (amount uint))
  (begin
    (asserts! (var-get contract-initialized) ERR_NOT_INITIALIZED)
    (asserts! (not (var-get contract-paused)) (err u111))
    (asserts! (is-authorized-minter tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-valid-token-type token-type) ERR_INVALID_TOKEN_TYPE)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    
    (let (
      (current-balance (get-balance-internal to token-type))
      (new-balance (+ current-balance amount))
    )
      ;; Check supply limits and update
      (if (is-eq token-type FOOD_TOKEN)
        (begin
          (asserts! (<= (+ (var-get food-total-supply) amount) MAX_SUPPLY) (err u112))
          (var-set food-total-supply (+ (var-get food-total-supply) amount))
          true
        )
        (begin
          (asserts! (<= (+ (var-get shelter-total-supply) amount) MAX_SUPPLY) (err u112))
          (var-set shelter-total-supply (+ (var-get shelter-total-supply) amount))
          true
        )
      )
      
      ;; Update balance
      (set-balance-internal to token-type new-balance)
      
      ;; Record transaction
      (unwrap! (record-transaction tx-sender to token-type amount) (err u113))
      
      (ok amount)
    )
  )
)

;; Transfer tokens
(define-public (transfer-tokens (to principal) (token-type uint) (amount uint))
  (begin
    (asserts! (var-get contract-initialized) ERR_NOT_INITIALIZED)
    (asserts! (not (var-get contract-paused)) (err u111))
    (asserts! (is-valid-token-type token-type) ERR_INVALID_TOKEN_TYPE)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    
    (let (
      (sender-balance (get-balance-internal tx-sender token-type))
      (recipient-balance (get-balance-internal to token-type))
    )
      (asserts! (>= sender-balance amount) ERR_INSUFFICIENT_BALANCE)
      
      ;; Update balances
      (set-balance-internal tx-sender token-type (- sender-balance amount))
      (set-balance-internal to token-type (+ recipient-balance amount))
      
      ;; Record transaction
      (unwrap! (record-transaction tx-sender to token-type amount) (err u113))
      
      (ok amount)
    )
  )
)

;; Burn tokens (remove from circulation)
(define-public (burn-tokens (token-type uint) (amount uint))
  (begin
    (asserts! (var-get contract-initialized) ERR_NOT_INITIALIZED)
    (asserts! (not (var-get contract-paused)) (err u111))
    (asserts! (is-valid-token-type token-type) ERR_INVALID_TOKEN_TYPE)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    
    (let ((current-balance (get-balance-internal tx-sender token-type)))
      (asserts! (>= current-balance amount) ERR_INSUFFICIENT_BALANCE)
      
      ;; Update balance and total supply
      (set-balance-internal tx-sender token-type (- current-balance amount))
      
      (if (is-eq token-type FOOD_TOKEN)
        (var-set food-total-supply (- (var-get food-total-supply) amount))
        (var-set shelter-total-supply (- (var-get shelter-total-supply) amount))
      )
      
      ;; Record burn transaction (to zero address)
      (unwrap! (record-transaction tx-sender 'SP000000000000000000002Q6VF78 token-type amount) (err u113))
      
      (ok amount)
    )
  )
)

;; =============================================================================
;; PUBLIC FUNCTIONS - READ-ONLY
;; =============================================================================

;; Get token balance for a holder
(define-read-only (get-balance (holder principal) (token-type uint))
  (ok (get-balance-internal holder token-type))
)

;; Get total supply for a token type
(define-read-only (get-total-supply (token-type uint))
  (if (is-eq token-type FOOD_TOKEN)
    (ok (var-get food-total-supply))
    (if (is-eq token-type SHELTER_TOKEN)
      (ok (var-get shelter-total-supply))
      ERR_INVALID_TOKEN_TYPE
    )
  )
)

;; Get token metadata
(define-read-only (get-token-metadata (token-type uint))
  (map-get? token-metadata { token-type: token-type })
)

;; Check if contract is initialized
(define-read-only (is-contract-initialized)
  (ok (var-get contract-initialized))
)

;; Check if contract is paused
(define-read-only (is-contract-paused)
  (ok (var-get contract-paused))
)

;; Get contract owner
(define-read-only (get-contract-owner)
  (ok (var-get contract-owner))
)

;; Get transaction history
(define-read-only (get-transaction (tx-id uint))
  (map-get? transaction-history { tx-id: tx-id })
)

;; Get current transaction counter
(define-read-only (get-transaction-counter)
  (ok (var-get tx-counter))
)

;; title: shelter-tokens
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

