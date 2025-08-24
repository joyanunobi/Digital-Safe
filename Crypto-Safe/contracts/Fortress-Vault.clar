;; CHRONOS VAULT - TIME-LOCKED STX ESCROW CONTRACT
;; A secure smart contract that enables users to create time-locked STX vaults
;; with customizable unlock periods, partial withdrawals, and multi-vault management.
;; Perfect for savings goals, vesting schedules, and delayed payments.

;; ERROR CONSTANTS - DESCRIPTIVE ERROR CODES
(define-constant ERR-UNAUTHORIZED-ACCESS-DENIED (err u1001))
(define-constant ERR-VAULT-NOT-FOUND-IN-REGISTRY (err u1002))
(define-constant ERR-VAULT-STILL-TIME-LOCKED (err u1003))
(define-constant ERR-INSUFFICIENT-STX-BALANCE-FOR-OPERATION (err u1004))
(define-constant ERR-INVALID-DEPOSIT-AMOUNT-PROVIDED (err u1005))
(define-constant ERR-INVALID-LOCK-DURATION-TOO-SHORT (err u1006))
(define-constant ERR-VAULT-CREATION-LIMIT-EXCEEDED (err u1007))
(define-constant ERR-ZERO-BALANCE-VAULT-OPERATION (err u1008))
(define-constant ERR-WITHDRAWAL-AMOUNT-EXCEEDS-VAULT-BALANCE (err u1009))
(define-constant ERR-INVALID-VAULT-IDENTIFIER-PROVIDED (err u1010))
(define-constant ERR-INVALID-STRING-INPUT-EMPTY-OR-NULL (err u1011))

;; CONTRACT CONFIGURATION CONSTANTS
(define-constant contract-deployer-address tx-sender)
(define-constant maximum-vaults-per-user-account u100)
(define-constant minimum-lock-duration-in-blocks u144) ;; ~1 day minimum lock
(define-constant vault-creation-service-fee u1000000) ;; 1 STX fee
(define-constant maximum-allowed-vault-identifier u999999999) ;; Maximum allowed vault ID

;; CONTRACT STATE VARIABLES
(define-data-var global-vault-counter-sequence uint u0)
(define-data-var total-locked-stx-value-across-all-vaults uint u0)
(define-data-var emergency-contract-pause-status bool false)

;; DATA STRUCTURE MAPS
;; Primary vault storage with comprehensive metadata
(define-map chronos-vault-registry-storage
  { vault-unique-identifier: uint }
  {
    vault-owner-principal: principal,
    locked-stx-amount: uint,
    unlock-target-block-height: uint,
    vault-creation-block-height: uint,
    last-interaction-block-timestamp: uint,
    user-defined-vault-label: (string-ascii 50)
  }
)

;; User's vault collection for efficient querying and portfolio management
(define-map user-vault-portfolio-collection
  { account-holder-principal: principal }
  { 
    owned-vault-identifiers-list: (list 100 uint),
    total-user-locked-stx-amount: uint,
    user-vault-count: uint
  }
)

;; Vault activity log for transparency and audit trail
(define-map vault-transaction-activity-log
  { vault-unique-identifier: uint, activity-sequence-index: uint }
  {
    transaction-action-type: (string-ascii 20),
    stx-amount-involved-in-transaction: uint,
    block-timestamp-of-activity: uint,
    transaction-initiator-principal: principal
  }
)

;; INPUT VALIDATION HELPER FUNCTIONS
;; Validate vault identifier is within acceptable range
(define-private (is-valid-vault-identifier-in-range (vault-identifier uint))
  (and (> vault-identifier u0) (<= vault-identifier maximum-allowed-vault-identifier))
)

;; Validate string input is not empty or null
(define-private (is-valid-non-empty-string-input (input-string (string-ascii 50)))
  (> (len input-string) u0)
)

;; Validate vault exists in registry and retrieve its complete data
(define-private (get-validated-vault-data-from-registry (vault-identifier uint))
  (if (is-valid-vault-identifier-in-range vault-identifier)
    (map-get? chronos-vault-registry-storage { vault-unique-identifier: vault-identifier })
    none
  )
)

;; VAULT CREATION & MANAGEMENT FUNCTIONS
;; Create a new time-locked vault with custom parameters and validation
(define-public (create-time-locked-stx-vault 
  (initial-deposit-stx-amount uint) 
  (lock-duration-in-blocks uint) 
  (user-vault-description (string-ascii 50)))
  (let
    (
      (new-vault-unique-identifier (+ (var-get global-vault-counter-sequence) u1))
      (calculated-vault-unlock-height (+ stacks-block-height lock-duration-in-blocks))
      (requesting-account-holder tx-sender)
      (existing-user-portfolio-data (default-to 
        { owned-vault-identifiers-list: (list), total-user-locked-stx-amount: u0, user-vault-count: u0 }
        (map-get? user-vault-portfolio-collection { account-holder-principal: requesting-account-holder })))
      (sanitized-vault-description (if (and 
                                        (is-some (some user-vault-description))
                                        (is-valid-non-empty-string-input user-vault-description)
                                        (<= (len user-vault-description) u50)) 
                                      user-vault-description 
                                      "Default Chronos Vault"))
    )
    
    ;; Comprehensive input validation before vault creation
    (asserts! (not (var-get emergency-contract-pause-status)) ERR-UNAUTHORIZED-ACCESS-DENIED)
    (asserts! (> initial-deposit-stx-amount u0) ERR-INVALID-DEPOSIT-AMOUNT-PROVIDED)
    (asserts! (>= lock-duration-in-blocks minimum-lock-duration-in-blocks) ERR-INVALID-LOCK-DURATION-TOO-SHORT)
    (asserts! (>= (stx-get-balance requesting-account-holder) (+ initial-deposit-stx-amount vault-creation-service-fee)) ERR-INSUFFICIENT-STX-BALANCE-FOR-OPERATION)
    (asserts! (< (get user-vault-count existing-user-portfolio-data) maximum-vaults-per-user-account) ERR-VAULT-CREATION-LIMIT-EXCEEDED)
    (asserts! (is-valid-vault-identifier-in-range new-vault-unique-identifier) ERR-INVALID-VAULT-IDENTIFIER-PROVIDED)
    
    ;; Process STX transfers for vault creation
    (try! (stx-transfer? initial-deposit-stx-amount requesting-account-holder (as-contract tx-sender)))
    (try! (stx-transfer? vault-creation-service-fee requesting-account-holder contract-deployer-address))
    
    ;; Register new vault in the chronos registry with validated data
    (map-set chronos-vault-registry-storage
      { vault-unique-identifier: new-vault-unique-identifier }
      {
        vault-owner-principal: requesting-account-holder,
        locked-stx-amount: initial-deposit-stx-amount,
        unlock-target-block-height: calculated-vault-unlock-height,
        vault-creation-block-height: stacks-block-height,
        last-interaction-block-timestamp: stacks-block-height,
        user-defined-vault-label: sanitized-vault-description
      }
    )
    
    ;; Update user's vault portfolio collection
    (map-set user-vault-portfolio-collection
      { account-holder-principal: requesting-account-holder }
      {
        owned-vault-identifiers-list: (unwrap! (as-max-len? 
          (append (get owned-vault-identifiers-list existing-user-portfolio-data) new-vault-unique-identifier) u100)
          ERR-VAULT-CREATION-LIMIT-EXCEEDED),
        total-user-locked-stx-amount: (+ (get total-user-locked-stx-amount existing-user-portfolio-data) initial-deposit-stx-amount),
        user-vault-count: (+ (get user-vault-count existing-user-portfolio-data) u1)
      }
    )
    
    ;; Update global contract state variables
    (var-set global-vault-counter-sequence new-vault-unique-identifier)
    (var-set total-locked-stx-value-across-all-vaults (+ (var-get total-locked-stx-value-across-all-vaults) initial-deposit-stx-amount))
    
    ;; Log vault creation activity with validated identifier
    (try! (log-vault-transaction-activity new-vault-unique-identifier u0 "VAULT_CREATED" initial-deposit-stx-amount requesting-account-holder))
    
    (ok new-vault-unique-identifier)
  )
)

;; Deposit additional STX funds into existing vault
(define-public (deposit-additional-stx-funds (target-vault-identifier uint) (additional-stx-amount uint))
  (let
    (
      (requesting-account-holder tx-sender)
      (sanitized-vault-identifier (if (and 
                                      (> target-vault-identifier u0)
                                      (is-valid-vault-identifier-in-range target-vault-identifier)) 
                                    target-vault-identifier 
                                    u0))
      (existing-vault-data (unwrap! (get-validated-vault-data-from-registry sanitized-vault-identifier) ERR-VAULT-NOT-FOUND-IN-REGISTRY))
      (validated-target-vault-identifier sanitized-vault-identifier)
    )
    
    ;; Input validation and authorization checks
    (asserts! (not (var-get emergency-contract-pause-status)) ERR-UNAUTHORIZED-ACCESS-DENIED)
    (asserts! (is-valid-vault-identifier-in-range sanitized-vault-identifier) ERR-INVALID-VAULT-IDENTIFIER-PROVIDED)
    (asserts! (is-eq (get vault-owner-principal existing-vault-data) requesting-account-holder) ERR-UNAUTHORIZED-ACCESS-DENIED)
    (asserts! (> additional-stx-amount u0) ERR-INVALID-DEPOSIT-AMOUNT-PROVIDED)
    (asserts! (>= (stx-get-balance requesting-account-holder) additional-stx-amount) ERR-INSUFFICIENT-STX-BALANCE-FOR-OPERATION)
    
    ;; Transfer additional STX to contract
    (try! (stx-transfer? additional-stx-amount requesting-account-holder (as-contract tx-sender)))
    
    (let
      (
        (updated-vault-stx-balance (+ (get locked-stx-amount existing-vault-data) additional-stx-amount))
      )
      
      ;; Update vault record with new balance using validated identifier
      (map-set chronos-vault-registry-storage
        { vault-unique-identifier: validated-target-vault-identifier }
        (merge existing-vault-data { 
          locked-stx-amount: updated-vault-stx-balance,
          last-interaction-block-timestamp: stacks-block-height
        })
      )
      
      ;; Update total locked value across all vaults
      (var-set total-locked-stx-value-across-all-vaults (+ (var-get total-locked-stx-value-across-all-vaults) additional-stx-amount))
      
      ;; Update user's portfolio total locked amount
      (match (map-get? user-vault-portfolio-collection { account-holder-principal: requesting-account-holder })
        existing-user-portfolio-data (map-set user-vault-portfolio-collection
          { account-holder-principal: requesting-account-holder }
          (merge existing-user-portfolio-data { total-user-locked-stx-amount: (+ (get total-user-locked-stx-amount existing-user-portfolio-data) additional-stx-amount) }))
        false
      )
      
      ;; Log deposit activity with validated identifier
      (try! (log-vault-transaction-activity validated-target-vault-identifier u1 "FUNDS_DEPOSITED" additional-stx-amount requesting-account-holder))
      
      (ok updated-vault-stx-balance)
    )
  )
)

;; WITHDRAWAL FUNCTIONS
;; Withdraw complete vault balance when time-lock has expired
(define-public (withdraw-complete-vault-balance (target-vault-identifier uint))
  (let 
    (
      (requesting-account-holder tx-sender)
      (sanitized-vault-identifier (if (and 
                                      (> target-vault-identifier u0)
                                      (is-valid-vault-identifier-in-range target-vault-identifier)) 
                                    target-vault-identifier 
                                    u0))
      (existing-vault-data (unwrap! (get-validated-vault-data-from-registry sanitized-vault-identifier) ERR-VAULT-NOT-FOUND-IN-REGISTRY))
      (validated-target-vault-identifier sanitized-vault-identifier)
    )
    
    ;; Comprehensive validation and authorization
    (asserts! (not (var-get emergency-contract-pause-status)) ERR-UNAUTHORIZED-ACCESS-DENIED)
    (asserts! (is-valid-vault-identifier-in-range sanitized-vault-identifier) ERR-INVALID-VAULT-IDENTIFIER-PROVIDED)
    (asserts! (is-eq (get vault-owner-principal existing-vault-data) requesting-account-holder) ERR-UNAUTHORIZED-ACCESS-DENIED)
    (asserts! (>= stacks-block-height (get unlock-target-block-height existing-vault-data)) ERR-VAULT-STILL-TIME-LOCKED)
    (asserts! (> (get locked-stx-amount existing-vault-data) u0) ERR-ZERO-BALANCE-VAULT-OPERATION)
    
    (let
      (
        (total-withdrawal-stx-amount (get locked-stx-amount existing-vault-data))
      )
      
      ;; Transfer complete STX balance back to vault owner
      (try! (as-contract (stx-transfer? total-withdrawal-stx-amount tx-sender requesting-account-holder)))
      
      ;; Update vault to zero balance using validated identifier
      (map-set chronos-vault-registry-storage
        { vault-unique-identifier: validated-target-vault-identifier }
        (merge existing-vault-data { 
          locked-stx-amount: u0,
          last-interaction-block-timestamp: stacks-block-height
        })
      )
      
      ;; Update global contract state
      (var-set total-locked-stx-value-across-all-vaults (- (var-get total-locked-stx-value-across-all-vaults) total-withdrawal-stx-amount))
      
      ;; Update user's portfolio collection
      (match (map-get? user-vault-portfolio-collection { account-holder-principal: requesting-account-holder })
        existing-user-portfolio-data (map-set user-vault-portfolio-collection
          { account-holder-principal: requesting-account-holder }
          (merge existing-user-portfolio-data { total-user-locked-stx-amount: (- (get total-user-locked-stx-amount existing-user-portfolio-data) total-withdrawal-stx-amount) }))
        false
      )
      
      ;; Log complete withdrawal activity with validated identifier
      (try! (log-vault-transaction-activity validated-target-vault-identifier u2 "FULL_WITHDRAWAL" total-withdrawal-stx-amount requesting-account-holder))
      
      (ok total-withdrawal-stx-amount)
    )
  )
)

;; Partial withdrawal from unlocked vault with specified amount
(define-public (withdraw-partial-vault-amount (target-vault-identifier uint) (requested-withdrawal-amount uint))
  (let
    (
      (requesting-account-holder tx-sender)
      (sanitized-vault-identifier (if (and 
                                      (> target-vault-identifier u0)
                                      (is-valid-vault-identifier-in-range target-vault-identifier)) 
                                    target-vault-identifier 
                                    u0))
      (existing-vault-data (unwrap! (get-validated-vault-data-from-registry sanitized-vault-identifier) ERR-VAULT-NOT-FOUND-IN-REGISTRY))
      (validated-target-vault-identifier sanitized-vault-identifier)
    )
    
    ;; Comprehensive validation for partial withdrawal
    (asserts! (not (var-get emergency-contract-pause-status)) ERR-UNAUTHORIZED-ACCESS-DENIED)
    (asserts! (is-valid-vault-identifier-in-range sanitized-vault-identifier) ERR-INVALID-VAULT-IDENTIFIER-PROVIDED)
    (asserts! (is-eq (get vault-owner-principal existing-vault-data) requesting-account-holder) ERR-UNAUTHORIZED-ACCESS-DENIED)
    (asserts! (>= stacks-block-height (get unlock-target-block-height existing-vault-data)) ERR-VAULT-STILL-TIME-LOCKED)
    (asserts! (> requested-withdrawal-amount u0) ERR-INVALID-DEPOSIT-AMOUNT-PROVIDED)
    (asserts! (>= (get locked-stx-amount existing-vault-data) requested-withdrawal-amount) ERR-WITHDRAWAL-AMOUNT-EXCEEDS-VAULT-BALANCE)
    
    (let
      (
        (calculated-remaining-vault-balance (- (get locked-stx-amount existing-vault-data) requested-withdrawal-amount))
      )
      
      ;; Transfer requested STX amount to vault owner
      (try! (as-contract (stx-transfer? requested-withdrawal-amount tx-sender requesting-account-holder)))
      
      ;; Update vault balance with remaining amount using validated identifier
      (map-set chronos-vault-registry-storage
        { vault-unique-identifier: validated-target-vault-identifier }
        (merge existing-vault-data { 
          locked-stx-amount: calculated-remaining-vault-balance,
          last-interaction-block-timestamp: stacks-block-height
        })
      )
      
      ;; Update global contract state
      (var-set total-locked-stx-value-across-all-vaults (- (var-get total-locked-stx-value-across-all-vaults) requested-withdrawal-amount))
      
      ;; Update user's portfolio collection
      (match (map-get? user-vault-portfolio-collection { account-holder-principal: requesting-account-holder })
        existing-user-portfolio-data (map-set user-vault-portfolio-collection
          { account-holder-principal: requesting-account-holder }
          (merge existing-user-portfolio-data { total-user-locked-stx-amount: (- (get total-user-locked-stx-amount existing-user-portfolio-data) requested-withdrawal-amount) }))
        false
      )
      
      ;; Log partial withdrawal activity with validated identifier
      (try! (log-vault-transaction-activity validated-target-vault-identifier u3 "PARTIAL_WITHDRAWAL" requested-withdrawal-amount requesting-account-holder))
      
      (ok calculated-remaining-vault-balance)
    )
  )
)

;; QUERY & ANALYTICS READ-ONLY FUNCTIONS
;; Get comprehensive vault information with identifier validation
(define-read-only (get-complete-vault-details (vault-identifier uint))
  (if (is-valid-vault-identifier-in-range vault-identifier)
    (map-get? chronos-vault-registry-storage { vault-unique-identifier: vault-identifier })
    none
  )
)

;; Get user's complete vault portfolio and statistics
(define-read-only (get-user-complete-vault-portfolio (account-holder-principal principal))
  (map-get? user-vault-portfolio-collection { account-holder-principal: account-holder-principal })
)

;; Check if specific vault is ready for withdrawal (time-lock expired)
(define-read-only (is-vault-time-lock-expired (vault-identifier uint))
  (match (get-validated-vault-data-from-registry vault-identifier)
    existing-vault-data (>= stacks-block-height (get unlock-target-block-height existing-vault-data))
    false
  )
)

;; Calculate remaining lock time in blocks for specific vault
(define-read-only (get-remaining-lock-blocks-for-vault (vault-identifier uint))
  (match (get-validated-vault-data-from-registry vault-identifier)
    existing-vault-data (if (>= stacks-block-height (get unlock-target-block-height existing-vault-data))
                           u0
                           (- (get unlock-target-block-height existing-vault-data) stacks-block-height))
    u0
  )
)

;; Get comprehensive contract-wide analytics and statistics
(define-read-only (get-chronos-contract-analytics)
  {
    total-vaults-created-since-deployment: (var-get global-vault-counter-sequence),
    total-stx-value-locked-across-all-vaults: (var-get total-locked-stx-value-across-all-vaults),
    current-stacks-block-height: stacks-block-height,
    contract-stx-balance-available: (stx-get-balance (as-contract tx-sender)),
    contract-operational-status: (if (var-get emergency-contract-pause-status) "PAUSED" "ACTIVE")
  }
)

;; Calculate user's total locked STX value across all owned vaults
(define-read-only (calculate-user-total-locked-stx-value (account-holder-principal principal))
  (match (map-get? user-vault-portfolio-collection { account-holder-principal: account-holder-principal })
    existing-user-portfolio-data (get total-user-locked-stx-amount existing-user-portfolio-data)
    u0
  )
)

;; UTILITY & ADMINISTRATIVE FUNCTIONS
;; Log vault transaction activity for transparency and audit trail with validation
(define-private (log-vault-transaction-activity 
  (vault-identifier uint) 
  (activity-sequence-index uint) 
  (transaction-action-type (string-ascii 20)) 
  (stx-amount-involved uint) 
  (transaction-initiator-principal principal))
  (begin
    (asserts! (is-valid-vault-identifier-in-range vault-identifier) ERR-INVALID-VAULT-IDENTIFIER-PROVIDED)
    (map-set vault-transaction-activity-log
      { vault-unique-identifier: vault-identifier, activity-sequence-index: activity-sequence-index }
      {
        transaction-action-type: transaction-action-type,
        stx-amount-involved-in-transaction: stx-amount-involved,
        block-timestamp-of-activity: stacks-block-height,
        transaction-initiator-principal: transaction-initiator-principal
      }
    )
    (ok true)
  )
)

;; Emergency pause toggle function (deployer only for security)
(define-public (toggle-emergency-contract-pause-status)
  (begin
    (asserts! (is-eq tx-sender contract-deployer-address) ERR-UNAUTHORIZED-ACCESS-DENIED)
    (var-set emergency-contract-pause-status (not (var-get emergency-contract-pause-status)))
    (ok (var-get emergency-contract-pause-status))
  )
)

;; Get vault transaction activity history with identifier validation
(define-read-only (get-vault-transaction-activity-history (vault-identifier uint) (activity-sequence-index uint))
  (if (is-valid-vault-identifier-in-range vault-identifier)
    (map-get? vault-transaction-activity-log { vault-unique-identifier: vault-identifier, activity-sequence-index: activity-sequence-index })
    none
  )
)