;; EcoCredit Protocol - Decentralized Carbon Offset & Land Restoration Token System
;; A blockchain-based ecosystem token that incentivizes environmental restoration
;; through verified carbon sequestration projects. Landowners and restoration
;; practitioners earn tokenized credits for measurable ecological impact including
;; reforestation, soil regeneration, wetland restoration, and biodiversity enhancement.
;; Features milestone-based verification, GPS-tracked project locations, and 
;; transferable carbon offset credits.

;; Error Constants
(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-INVALID-PROJECT-OWNER (err u101))
(define-constant ERR-INSUFFICIENT-TOKEN-BALANCE (err u102))
(define-constant ERR-PROJECT-DOES-NOT-EXIST (err u103))
(define-constant ERR-DUPLICATE-PROJECT-REGISTRATION (err u104))
(define-constant ERR-INVALID-AMOUNT-SPECIFIED (err u105))
(define-constant ERR-PROJECT-NOT-VERIFIED (err u106))
(define-constant ERR-PROJECT-ALREADY-VERIFIED (err u107))
(define-constant ERR-INVALID-GPS-COORDINATES (err u108))
(define-constant ERR-TOKEN-TRANSFER-FAILED (err u109))
(define-constant ERR-MILESTONE-DOES-NOT-EXIST (err u110))
(define-constant ERR-MILESTONE-ALREADY-COMPLETED (err u111))
(define-constant ERR-INVALID-VERIFIER-STATUS (err u112))
(define-constant ERR-INVALID-PRINCIPAL (err u113))
(define-constant ERR-INVALID-STRING-INPUT (err u114))

;; Protocol Configuration Constants
(define-constant contract-deployer tx-sender)
(define-constant token-full-name "EcoCredit Restoration Token")
(define-constant token-ticker-symbol "ECRT")
(define-constant token-decimal-places u6)
(define-constant latitude-min-value -90000000)
(define-constant latitude-max-value 90000000)
(define-constant longitude-min-value -180000000)
(define-constant longitude-max-value 180000000)

;; State Variables
(define-data-var circulating-token-supply uint u0)
(define-data-var total-registered-projects uint u0)

;; Token Balance & Allowance Storage
(define-map user-token-balances principal uint)
(define-map spending-allowances {token-owner: principal, authorized-spender: principal} uint)

;; Restoration Project Registry
(define-map ecological-restoration-projects
  uint
  {
    project-creator: principal,
    geographic-location: (string-utf8 256),
    restoration-area-hectares: uint,
    ecological-intervention-type: (string-ascii 64),
    verification-status: bool,
    accumulated-token-rewards: uint,
    estimated-carbon-offset-tons: uint,
    gps-latitude: int,
    gps-longitude: int,
    registration-block-height: uint
  }
)

;; Project Milestone Tracking
(define-map restoration-milestones
  {restoration-project-id: uint, checkpoint-identifier: uint}
  {
    milestone-description: (string-utf8 256),
    token-reward-amount: uint,
    achievement-status: bool,
    verification-authority: (optional principal),
    completion-block-height: (optional uint)
  }
)

;; Authorized Verifier Registry
(define-map authorized-project-verifiers principal bool)

;; Private Helper Functions - Balance Retrieval
(define-private (fetch-account-balance (wallet-address principal))
  (default-to u0 (map-get? user-token-balances wallet-address))
)

(define-private (fetch-spending-allowance (token-holder principal) (delegated-spender principal))
  (default-to u0 (map-get? spending-allowances {token-owner: token-holder, authorized-spender: delegated-spender}))
)

;; Private Helper Functions - Validation
(define-private (validate-gps-latitude (latitude-value int))
  (and (>= latitude-value latitude-min-value) (<= latitude-value latitude-max-value))
)

(define-private (validate-gps-longitude (longitude-value int))
  (and (>= longitude-value longitude-min-value) (<= longitude-value longitude-max-value))
)

(define-private (validate-positive-amount (amount-value uint))
  (> amount-value u0)
)

(define-private (check-contract-owner-privileges)
  (is-eq tx-sender contract-deployer)
)

(define-private (check-verifier-authorization (account-address principal))
  (default-to false (map-get? authorized-project-verifiers account-address))
)

(define-private (has-verification-authority)
  (or (check-contract-owner-privileges) (check-verifier-authorization tx-sender))
)

(define-private (validate-principal (address principal))
  (not (is-eq address contract-deployer))
)

(define-private (validate-string-length (text (string-utf8 256)))
  (> (len text) u0)
)

(define-private (validate-ascii-string-length (text (string-ascii 64)))
  (> (len text) u0)
)

;; Public Read-Only Functions - Token Information
(define-read-only (get-token-name)
  (ok token-full-name)
)

(define-read-only (get-token-symbol)
  (ok token-ticker-symbol)
)

(define-read-only (get-token-decimals)
  (ok token-decimal-places)
)

(define-read-only (get-current-total-supply)
  (ok (var-get circulating-token-supply))
)

(define-read-only (get-account-token-balance (account-holder principal))
  (ok (fetch-account-balance account-holder))
)

(define-read-only (get-approved-allowance (token-holder principal) (delegated-spender principal))
  (ok (fetch-spending-allowance token-holder delegated-spender))
)

;; Public Read-Only Functions - Project Information
(define-read-only (get-restoration-project-details (project-identifier uint))
  (ok (map-get? ecological-restoration-projects project-identifier))
)

(define-read-only (get-project-milestone-details (project-identifier uint) (checkpoint-id uint))
  (ok (map-get? restoration-milestones {restoration-project-id: project-identifier, checkpoint-identifier: checkpoint-id}))
)

(define-read-only (check-verifier-status (account-address principal))
  (ok (check-verifier-authorization account-address))
)

(define-read-only (get-total-project-count)
  (ok (var-get total-registered-projects))
)

;; Public Functions - Core Token Operations
(define-public (execute-token-transfer 
    (transfer-amount uint) 
    (sender-address principal) 
    (recipient-address principal) 
    (transfer-memo (optional (buff 34))))
  (let
    (
      (sender-current-balance (fetch-account-balance sender-address))
      (recipient-current-balance (fetch-account-balance recipient-address))
    )
    (asserts! (is-eq tx-sender sender-address) ERR-INVALID-PROJECT-OWNER)
    (asserts! (validate-positive-amount transfer-amount) ERR-INVALID-AMOUNT-SPECIFIED)
    (asserts! (>= sender-current-balance transfer-amount) ERR-INSUFFICIENT-TOKEN-BALANCE)
    ;; Validate recipient address is not zero/invalid
    (asserts! (not (is-eq recipient-address sender-address)) ERR-INVALID-PRINCIPAL)
    
    (map-set user-token-balances sender-address (- sender-current-balance transfer-amount))
    (map-set user-token-balances recipient-address (+ recipient-current-balance transfer-amount))
    
    (print {
      action: "token-transfer-executed",
      from-address: sender-address,
      to-address: recipient-address,
      token-amount: transfer-amount,
      attached-memo: transfer-memo,
      block: stacks-block-height
    })
    (ok true)
  )
)

(define-public (approve-spending-allowance (delegated-spender principal) (approved-amount uint))
  (begin
    (asserts! (validate-positive-amount approved-amount) ERR-INVALID-AMOUNT-SPECIFIED)
    ;; Validate spender is not the token owner
    (asserts! (not (is-eq delegated-spender tx-sender)) ERR-INVALID-PRINCIPAL)
    
    (map-set spending-allowances {token-owner: tx-sender, authorized-spender: delegated-spender} approved-amount)
    
    (print {
      action: "allowance-approved",
      token-holder: tx-sender,
      authorized-spender: delegated-spender,
      approved-amount: approved-amount,
      block: stacks-block-height
    })
    (ok true)
  )
)

(define-public (execute-delegated-transfer 
    (transfer-amount uint) 
    (token-holder principal) 
    (final-recipient principal) 
    (transfer-memo (optional (buff 34))))
  (let
    (
      (current-allowance (fetch-spending-allowance token-holder tx-sender))
      (holder-balance (fetch-account-balance token-holder))
      (recipient-balance (fetch-account-balance final-recipient))
    )
    (asserts! (validate-positive-amount transfer-amount) ERR-INVALID-AMOUNT-SPECIFIED)
    (asserts! (>= current-allowance transfer-amount) ERR-INSUFFICIENT-TOKEN-BALANCE)
    (asserts! (>= holder-balance transfer-amount) ERR-INSUFFICIENT-TOKEN-BALANCE)
    ;; Validate recipient is not the same as holder
    (asserts! (not (is-eq final-recipient token-holder)) ERR-INVALID-PRINCIPAL)
    
    (map-set spending-allowances {token-owner: token-holder, authorized-spender: tx-sender} (- current-allowance transfer-amount))
    (map-set user-token-balances token-holder (- holder-balance transfer-amount))
    (map-set user-token-balances final-recipient (+ recipient-balance transfer-amount))
    
    (print {
      action: "delegated-transfer-executed",
      original-owner: token-holder,
      spender: tx-sender,
      final-recipient: final-recipient,
      token-amount: transfer-amount,
      attached-memo: transfer-memo,
      block: stacks-block-height
    })
    (ok true)
  )
)

;; Public Functions - Project Registration & Management
(define-public (register-restoration-project
    (site-location (string-utf8 256))
    (restoration-area uint)
    (intervention-category (string-ascii 64))
    (site-latitude int)
    (site-longitude int)
  )
  (let
    (
      (new-project-identifier (+ (var-get total-registered-projects) u1))
    )
    (asserts! (validate-positive-amount restoration-area) ERR-INVALID-AMOUNT-SPECIFIED)
    (asserts! (validate-gps-latitude site-latitude) ERR-INVALID-GPS-COORDINATES)
    (asserts! (validate-gps-longitude site-longitude) ERR-INVALID-GPS-COORDINATES)
    ;; Validate string inputs are not empty
    (asserts! (validate-string-length site-location) ERR-INVALID-STRING-INPUT)
    (asserts! (validate-ascii-string-length intervention-category) ERR-INVALID-STRING-INPUT)
    
    (map-set ecological-restoration-projects new-project-identifier {
      project-creator: tx-sender,
      geographic-location: site-location,
      restoration-area-hectares: restoration-area,
      ecological-intervention-type: intervention-category,
      verification-status: false,
      accumulated-token-rewards: u0,
      estimated-carbon-offset-tons: u0,
      gps-latitude: site-latitude,
      gps-longitude: site-longitude,
      registration-block-height: stacks-block-height
    })
    
    (var-set total-registered-projects new-project-identifier)
    
    (print {
      action: "project-registered",
      project-id: new-project-identifier,
      registrant: tx-sender,
      location: site-location,
      area-hectares: restoration-area,
      project-type: intervention-category,
      block: stacks-block-height
    })
    (ok new-project-identifier)
  )
)

(define-public (verify-restoration-project 
    (project-identifier uint) 
    (carbon-sequestration-estimate uint))
  (let
    (
      (project-data (unwrap! (map-get? ecological-restoration-projects project-identifier) ERR-PROJECT-DOES-NOT-EXIST))
    )
    (asserts! (has-verification-authority) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-eq (get verification-status project-data) false) ERR-PROJECT-ALREADY-VERIFIED)
    (asserts! (validate-positive-amount carbon-sequestration-estimate) ERR-INVALID-AMOUNT-SPECIFIED)
    
    (map-set ecological-restoration-projects project-identifier 
      (merge project-data {
        verification-status: true,
        estimated-carbon-offset-tons: carbon-sequestration-estimate
      })
    )
    
    (print {
      action: "project-verification-completed",
      project-id: project-identifier,
      verifying-authority: tx-sender,
      carbon-offset-tons: carbon-sequestration-estimate,
      block: stacks-block-height
    })
    (ok true)
  )
)

;; Public Functions - Token Minting
(define-public (mint-restoration-tokens (project-identifier uint) (token-mint-amount uint))
  (let
    (
      (project-data (unwrap! (map-get? ecological-restoration-projects project-identifier) ERR-PROJECT-DOES-NOT-EXIST))
      (project-owner-address (get project-creator project-data))
      (current-owner-balance (fetch-account-balance project-owner-address))
      (current-project-rewards (get accumulated-token-rewards project-data))
    )
    (asserts! (check-contract-owner-privileges) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (get verification-status project-data) ERR-PROJECT-NOT-VERIFIED)
    (asserts! (validate-positive-amount token-mint-amount) ERR-INVALID-AMOUNT-SPECIFIED)
    
    (map-set user-token-balances project-owner-address (+ current-owner-balance token-mint-amount))
    (var-set circulating-token-supply (+ (var-get circulating-token-supply) token-mint-amount))
    
    (map-set ecological-restoration-projects project-identifier 
      (merge project-data {
        accumulated-token-rewards: (+ current-project-rewards token-mint-amount)
      })
    )
    
    (print {
      action: "tokens-minted-for-project",
      project-id: project-identifier,
      beneficiary: project-owner-address,
      minted-amount: token-mint-amount,
      total-supply: (var-get circulating-token-supply),
      block: stacks-block-height
    })
    (ok true)
  )
)

;; Public Functions - Milestone Management
(define-public (create-project-milestone
    (project-identifier uint)
    (checkpoint-id uint)
    (milestone-summary (string-utf8 256))
    (reward-token-amount uint)
  )
  (let
    (
      (project-data (unwrap! (map-get? ecological-restoration-projects project-identifier) ERR-PROJECT-DOES-NOT-EXIST))
    )
    (asserts! (is-eq tx-sender (get project-creator project-data)) ERR-INVALID-PROJECT-OWNER)
    (asserts! (validate-positive-amount reward-token-amount) ERR-INVALID-AMOUNT-SPECIFIED)
    ;; Validate checkpoint-id is reasonable (not zero)
    (asserts! (> checkpoint-id u0) ERR-INVALID-AMOUNT-SPECIFIED)
    ;; Validate milestone description is not empty
    (asserts! (validate-string-length milestone-summary) ERR-INVALID-STRING-INPUT)
    
    (map-set restoration-milestones 
      {restoration-project-id: project-identifier, checkpoint-identifier: checkpoint-id} 
      {
        milestone-description: milestone-summary,
        token-reward-amount: reward-token-amount,
        achievement-status: false,
        verification-authority: none,
        completion-block-height: none
      }
    )
    
    (print {
      action: "milestone-created",
      project-id: project-identifier,
      milestone-id: checkpoint-id,
      reward-amount: reward-token-amount,
      block: stacks-block-height
    })
    (ok true)
  )
)

(define-public (verify-milestone-completion 
    (project-identifier uint) 
    (checkpoint-id uint))
  (let
    (
      (project-data (unwrap! (map-get? ecological-restoration-projects project-identifier) ERR-PROJECT-DOES-NOT-EXIST))
      (milestone-data (unwrap! (map-get? restoration-milestones {restoration-project-id: project-identifier, checkpoint-identifier: checkpoint-id}) ERR-MILESTONE-DOES-NOT-EXIST))
    )
    (asserts! (has-verification-authority) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-eq (get achievement-status milestone-data) false) ERR-MILESTONE-ALREADY-COMPLETED)
    (asserts! (get verification-status project-data) ERR-PROJECT-NOT-VERIFIED)
    ;; Validate checkpoint-id is reasonable (not zero)
    (asserts! (> checkpoint-id u0) ERR-INVALID-AMOUNT-SPECIFIED)
    
    (map-set restoration-milestones 
      {restoration-project-id: project-identifier, checkpoint-identifier: checkpoint-id}
      (merge milestone-data {
        achievement-status: true,
        verification-authority: (some tx-sender),
        completion-block-height: (some stacks-block-height)
      })
    )
    
    (try! (mint-restoration-tokens project-identifier (get token-reward-amount milestone-data)))
    
    (print {
      action: "milestone-verified-and-rewarded",
      project-id: project-identifier,
      milestone-id: checkpoint-id,
      verifier: tx-sender,
      reward-issued: (get token-reward-amount milestone-data),
      block: stacks-block-height
    })
    (ok true)
  )
)

;; Public Functions - Administrative Operations
(define-public (register-authorized-verifier (verifier-address principal))
  (begin
    (asserts! (check-contract-owner-privileges) ERR-UNAUTHORIZED-ACCESS)
    ;; Validate verifier address is not the contract deployer
    (asserts! (not (is-eq verifier-address contract-deployer)) ERR-INVALID-PRINCIPAL)
    
    (map-set authorized-project-verifiers verifier-address true)
    
    (print {
      action: "verifier-registered",
      verifier-account: verifier-address,
      registered-by: tx-sender,
      block: stacks-block-height
    })
    (ok true)
  )
)

(define-public (revoke-verifier-authorization (verifier-address principal))
  (begin
    (asserts! (check-contract-owner-privileges) ERR-UNAUTHORIZED-ACCESS)
    ;; Validate verifier address exists in the system
    (asserts! (is-some (map-get? authorized-project-verifiers verifier-address)) ERR-INVALID-VERIFIER-STATUS)
    
    (map-set authorized-project-verifiers verifier-address false)
    
    (print {
      action: "verifier-authorization-revoked",
      verifier-account: verifier-address,
      revoked-by: tx-sender,
      block: stacks-block-height
    })
    (ok true)
  )
)