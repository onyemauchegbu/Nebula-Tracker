;; Celestial Discovery Token System (CDTS)
;; A decentralized token ecosystem for incentivizing and validating
;; astronomical observations. Observers record celestial discoveries
;; and receive token rewards upon expert verification. The system
;; tracks observer contributions, maintains observation records with
;; astronomical coordinates, and provides a transparent reward mechanism
;; for citizen scientists and professional astronomers.

;; ERROR CONSTANTS
(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-INSUFFICIENT-TOKEN-BALANCE (err u101))
(define-constant ERR-INVALID-TOKEN-AMOUNT (err u102))
(define-constant ERR-OBSERVATION-ALREADY-VERIFIED (err u103))
(define-constant ERR-OBSERVATION-RECORD-NOT-FOUND (err u104))
(define-constant ERR-INVALID-CELESTIAL-DATA (err u105))
(define-constant ERR-TRANSFER-PERMISSION-DENIED (err u106))
(define-constant ERR-ALLOWANCE-EXCEEDED (err u107))
(define-constant ERR-INVALID-PRINCIPAL (err u108))

;; CONTRACT CONFIGURATION CONSTANTS
(define-constant contract-administrator tx-sender)
(define-constant token-full-name "Celestial Discovery Token")
(define-constant token-ticker-symbol "CDT")
(define-constant token-decimal-places u6)
(define-constant initial-observation-id u0)
(define-constant minimum-reward-threshold u1000000)
(define-constant BURN-ADDRESS 'SP000000000000000000002Q6VF78)

;; STATE VARIABLES
(define-data-var current-token-supply uint u0)
(define-data-var latest-observation-identifier uint initial-observation-id)

;; DATA STORAGE STRUCTURES
;; Token holder balances
(define-map token-holder-balances 
  principal 
  uint
)

;; Spending permissions between accounts
(define-map token-spending-allowances 
  {token-owner: principal, authorized-spender: principal} 
  uint
)

;; Celestial observation records
(define-map celestial-observation-registry
  uint
  {
    discovering-astronomer: principal,
    observed-celestial-body: (string-ascii 64),
    sky-position: {right-ascension: uint, declination: uint},
    observation-block-height: uint,
    verification-status: bool,
    token-reward-issued: uint
  }
)

;; Observer performance metrics
(define-map astronomer-contribution-metrics
  principal
  {
    lifetime-observation-count: uint,
    validated-observation-count: uint,
    cumulative-token-rewards: uint
  }
)

;; FUNGIBLE TOKEN DEFINITION
(define-fungible-token celestial-discovery-token)

;; PRIVATE UTILITY FUNCTIONS
(define-private (retrieve-account-balance (account-address principal))
  (default-to u0 (map-get? token-holder-balances account-address))
)

(define-private (retrieve-spending-allowance (owner-address principal) (spender-address principal))
  (default-to u0 
    (map-get? token-spending-allowances 
      {token-owner: owner-address, authorized-spender: spender-address}
    )
  )
)

(define-private (retrieve-astronomer-metrics (astronomer-address principal))
  (default-to 
    {
      lifetime-observation-count: u0, 
      validated-observation-count: u0, 
      cumulative-token-rewards: u0
    }
    (map-get? astronomer-contribution-metrics astronomer-address)
  )
)

(define-private (is-valid-principal (address principal))
  (not (is-eq address BURN-ADDRESS))
)

(define-private (execute-token-mint (token-quantity uint) (receiving-address principal))
  (begin
    (try! (ft-mint? celestial-discovery-token token-quantity receiving-address))
    (map-set token-holder-balances 
      receiving-address 
      (+ (retrieve-account-balance receiving-address) token-quantity)
    )
    (var-set current-token-supply (+ (var-get current-token-supply) token-quantity))
    (ok true)
  )
)

(define-private (execute-token-transfer 
    (transfer-amount uint) 
    (from-address principal) 
    (to-address principal))
  (begin
    (try! (ft-transfer? celestial-discovery-token transfer-amount from-address to-address))
    (map-set token-holder-balances 
      from-address 
      (- (retrieve-account-balance from-address) transfer-amount)
    )
    (map-set token-holder-balances 
      to-address 
      (+ (retrieve-account-balance to-address) transfer-amount)
    )
    (ok true)
  )
)

(define-private (increment-observation-counter)
  (let
    (
      (next-observation-id (+ (var-get latest-observation-identifier) u1))
    )
    (var-set latest-observation-identifier next-observation-id)
    next-observation-id
  )
)

;; READ-ONLY QUERY FUNCTIONS
(define-read-only (get-token-name)
  (ok token-full-name)
)

(define-read-only (get-token-symbol)
  (ok token-ticker-symbol)
)

(define-read-only (get-token-decimals)
  (ok token-decimal-places)
)

(define-read-only (get-total-supply)
  (ok (var-get current-token-supply))
)

(define-read-only (get-balance-of (account-address principal))
  (ok (retrieve-account-balance account-address))
)

(define-read-only (get-allowance (owner-address principal) (spender-address principal))
  (ok (retrieve-spending-allowance owner-address spender-address))
)

(define-read-only (get-observation-details (observation-identifier uint))
  (ok (map-get? celestial-observation-registry observation-identifier))
)

(define-read-only (get-astronomer-statistics (astronomer-address principal))
  (ok (map-get? astronomer-contribution-metrics astronomer-address))
)

(define-read-only (get-total-observations-recorded)
  (ok (var-get latest-observation-identifier))
)

(define-read-only (check-if-observation-verified (observation-identifier uint))
  (match (map-get? celestial-observation-registry observation-identifier)
    observation-data (ok (get verification-status observation-data))
    (ok false)
  )
)

;; TOKEN TRANSFER OPERATIONS
(define-public (transfer-tokens 
    (transfer-amount uint) 
    (sender-address principal) 
    (recipient-address principal) 
    (transfer-memo (optional (buff 34))))
  (begin
    (asserts! (is-eq tx-sender sender-address) ERR-TRANSFER-PERMISSION-DENIED)
    (asserts! (> transfer-amount u0) ERR-INVALID-TOKEN-AMOUNT)
    (asserts! 
      (>= (retrieve-account-balance sender-address) transfer-amount) 
      ERR-INSUFFICIENT-TOKEN-BALANCE
    )
    (asserts! (is-valid-principal recipient-address) ERR-INVALID-PRINCIPAL)
    
    (try! (execute-token-transfer transfer-amount sender-address recipient-address))
    
    (print {
      action: "token-transfer",
      from: sender-address,
      to: recipient-address,
      amount: transfer-amount,
      memo: transfer-memo,
      block: stacks-block-height
    })
    (ok true)
  )
)

(define-public (approve-spender (spender-address principal) (approved-amount uint))
  (begin
    (asserts! (> approved-amount u0) ERR-INVALID-TOKEN-AMOUNT)
    (asserts! (is-valid-principal spender-address) ERR-INVALID-PRINCIPAL)
    
    (map-set token-spending-allowances 
      {token-owner: tx-sender, authorized-spender: spender-address} 
      approved-amount
    )
    
    (print {
      action: "spending-approval",
      owner: tx-sender,
      spender: spender-address,
      amount: approved-amount,
      block: stacks-block-height
    })
    (ok true)
  )
)

(define-public (transfer-from-approved 
    (transfer-amount uint) 
    (owner-address principal) 
    (recipient-address principal) 
    (transfer-memo (optional (buff 34))))
  (let
    (
      (current-allowance (retrieve-spending-allowance owner-address tx-sender))
    )
    (asserts! (> transfer-amount u0) ERR-INVALID-TOKEN-AMOUNT)
    (asserts! (>= current-allowance transfer-amount) ERR-ALLOWANCE-EXCEEDED)
    (asserts! 
      (>= (retrieve-account-balance owner-address) transfer-amount) 
      ERR-INSUFFICIENT-TOKEN-BALANCE
    )
    (asserts! (is-valid-principal recipient-address) ERR-INVALID-PRINCIPAL)
    
    (try! (execute-token-transfer transfer-amount owner-address recipient-address))
    
    (map-set token-spending-allowances 
      {token-owner: owner-address, authorized-spender: tx-sender} 
      (- current-allowance transfer-amount)
    )
    
    (print {
      action: "delegated-transfer",
      owner: owner-address,
      spender: tx-sender,
      recipient: recipient-address,
      amount: transfer-amount,
      memo: transfer-memo,
      block: stacks-block-height
    })
    (ok true)
  )
)

;; ASTRONOMICAL OBSERVATION OPERATIONS
(define-public (submit-celestial-observation 
    (celestial-body-name (string-ascii 64))
    (right-ascension-coordinate uint)
    (declination-coordinate uint))
  (let
    (
      (new-observation-id (increment-observation-counter))
      (current-astronomer-stats (retrieve-astronomer-metrics tx-sender))
    )
    (asserts! (> (len celestial-body-name) u0) ERR-INVALID-CELESTIAL-DATA)
    
    (map-set celestial-observation-registry new-observation-id
      {
        discovering-astronomer: tx-sender,
        observed-celestial-body: celestial-body-name,
        sky-position: {
          right-ascension: right-ascension-coordinate, 
          declination: declination-coordinate
        },
        observation-block-height: stacks-block-height,
        verification-status: false,
        token-reward-issued: u0
      }
    )
    
    (map-set astronomer-contribution-metrics tx-sender
      (merge current-astronomer-stats 
        {
          lifetime-observation-count: (+ (get lifetime-observation-count current-astronomer-stats) u1)
        }
      )
    )
    
    (print {
      action: "observation-submitted",
      observation-id: new-observation-id,
      astronomer: tx-sender,
      celestial-body: celestial-body-name,
      coordinates: {
        ra: right-ascension-coordinate, 
        dec: declination-coordinate
      },
      block: stacks-block-height
    })
    (ok new-observation-id)
  )
)

(define-public (validate-and-reward-observation 
    (observation-identifier uint) 
    (reward-token-amount uint))
  (let
    (
      (observation-record 
        (unwrap! 
          (map-get? celestial-observation-registry observation-identifier) 
          ERR-OBSERVATION-RECORD-NOT-FOUND
        )
      )
      (astronomer-address (get discovering-astronomer observation-record))
      (current-astronomer-stats (retrieve-astronomer-metrics astronomer-address))
    )
    (asserts! (is-eq tx-sender contract-administrator) ERR-UNAUTHORIZED-ACCESS)
    (asserts! 
      (not (get verification-status observation-record)) 
      ERR-OBSERVATION-ALREADY-VERIFIED
    )
    (asserts! (>= reward-token-amount minimum-reward-threshold) ERR-INVALID-TOKEN-AMOUNT)
    
    (map-set celestial-observation-registry observation-identifier
      (merge observation-record 
        {
          verification-status: true, 
          token-reward-issued: reward-token-amount
        }
      )
    )
    
    (map-set astronomer-contribution-metrics astronomer-address
      (merge current-astronomer-stats 
        {
          validated-observation-count: 
            (+ (get validated-observation-count current-astronomer-stats) u1),
          cumulative-token-rewards: 
            (+ (get cumulative-token-rewards current-astronomer-stats) reward-token-amount)
        }
      )
    )
    
    (try! (execute-token-mint reward-token-amount astronomer-address))
    
    (print {
      action: "observation-validated",
      observation-id: observation-identifier,
      astronomer: astronomer-address,
      reward: reward-token-amount,
      validator: tx-sender,
      block: stacks-block-height
    })
    (ok true)
  )
)

;; ADMINISTRATIVE FUNCTIONS
(define-public (mint-tokens-to-address 
    (mint-amount uint) 
    (recipient-address principal))
  (begin
    (asserts! (is-eq tx-sender contract-administrator) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (> mint-amount u0) ERR-INVALID-TOKEN-AMOUNT)
    (asserts! (is-valid-principal recipient-address) ERR-INVALID-PRINCIPAL)
    
    (try! (execute-token-mint mint-amount recipient-address))
    
    (print {
      action: "administrative-mint",
      recipient: recipient-address,
      amount: mint-amount,
      administrator: tx-sender,
      block: stacks-block-height
    })
    (ok true)
  )
)

;; CONTRACT INITIALIZATION
(begin
  (var-set current-token-supply u0)
  (var-set latest-observation-identifier initial-observation-id)
)