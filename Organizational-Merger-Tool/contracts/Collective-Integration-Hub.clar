;; Decentralized Autonomous Organization Merger Protocol
;; 
;; A comprehensive smart contract protocol that enables secure and democratic mergers
;; between two DAOs through governance voting, asset consolidation, and automated
;; execution. This contract facilitates the complete merger lifecycle from proposal
;; creation to final execution with proper quorum validation and member consensus.
;;
;; Key Features:
;; - Multi-DAO registration and management system
;; - Democratic voting mechanism with weighted voting power
;; - Automated asset consolidation and treasury management
;; - Secure proposal lifecycle with time-bound voting periods
;; - Emergency pause functionality for contract security
;; - Comprehensive audit trail and state management

;; ERROR CONSTANTS
(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-INVALID-PROPOSAL-DATA (err u101))
(define-constant ERR-VOTING-PERIOD-EXPIRED (err u102))
(define-constant ERR-VOTING-STILL-ACTIVE (err u103))
(define-constant ERR-DUPLICATE-VOTE-ATTEMPT (err u104))
(define-constant ERR-MERGER-NOT-APPROVED (err u105))
(define-constant ERR-MERGER-ALREADY-EXECUTED (err u106))
(define-constant ERR-INSUFFICIENT-VOTE-COUNT (err u107))
(define-constant ERR-INVALID-DAO-REFERENCE (err u108))
(define-constant ERR-MERGER-PROPOSAL-EXISTS (err u109))
(define-constant ERR-INVALID-VOTING-DURATION (err u110))
(define-constant ERR-CONTRACT-PAUSED-STATE (err u111))
(define-constant ERR-EMPTY-DAO-NAME (err u112))
(define-constant ERR-ZERO-VOTING-POWER (err u113))
(define-constant ERR-IDENTICAL-DAO-MERGER (err u114))
(define-constant ERR-INACTIVE-DAO-STATE (err u115))

;; PROTOCOL CONSTANTS
(define-constant contract-administrator tx-sender)
(define-constant minimum-voting-duration-blocks u144)    ;; Approximately 1 day in blocks
(define-constant maximum-voting-duration-blocks u1008)   ;; Approximately 1 week in blocks
(define-constant required-quorum-percentage u51)         ;; 51% quorum requirement
(define-constant maximum-dao-name-character-length u50)
(define-constant maximum-asset-type-entries u10)
(define-constant maximum-treasury-balance-limit u1000000000000)
(define-constant maximum-voting-power-allocation u1000000)

;; CORE DATA STRUCTURES

;; Comprehensive DAO registry with metadata and state
(define-map registered-dao-entities-directory
  { dao-unique-identifier: uint }
  {
    organization-display-name: (string-ascii 50),
    governance-token-contract-address: principal,
    current-treasury-balance-amount: uint,
    active-member-count-total: uint,
    operational-status-flag: bool,
    registration-block-height-timestamp: uint,
    last-activity-block-timestamp: uint
  }
)

;; Detailed merger proposal tracking
(define-map active-merger-proposals-registry
  { merger-proposal-unique-identifier: uint }
  {
    source-dao-unique-identifier: uint,
    target-dao-unique-identifier: uint,
    proposal-creator-principal-address: principal,
    merged-organization-display-name: (string-ascii 50),
    voting-commencement-block-height: uint,
    voting-conclusion-block-height: uint,
    affirmative-vote-count-total: uint,
    negative-vote-count-total: uint,
    total-eligible-voting-power-weight: uint,
    execution-completed-status-flag: bool,
    approval-status-determination: bool,
    proposal-creation-block-timestamp: uint
  }
)

;; Individual member voting records
(define-map member-voting-records-history
  { merger-proposal-unique-identifier: uint, voting-member-principal-address: principal }
  {
    vote-decision-boolean-choice: bool,
    allocated-voting-power-weight: uint,
    vote-submission-block-timestamp: uint,
    member-dao-affiliation-identifier: uint
  }
)

;; DAO membership and voting power registry
(define-map dao-membership-registry-directory
  { dao-unique-identifier: uint, member-principal-address: principal }
  {
    assigned-voting-power-allocation: uint,
    membership-start-block-timestamp: uint,
    membership-active-status-flag: bool,
    last-voting-activity-timestamp: uint
  }
)

;; Post-merger asset consolidation records
(define-map consolidated-merger-assets-registry
  { merger-proposal-unique-identifier: uint }
  {
    combined-treasury-value-total: uint,
    consolidated-member-count-sum: uint,
    new-dao-unique-identifier: uint,
    asset-breakdown-categorization: (list 10 { asset-category-name: (string-ascii 20), asset-value-amount: uint }),
    merger-execution-block-timestamp: uint
  }
)

;; CONTRACT STATE VARIABLES
(define-data-var next-available-dao-identifier uint u1)
(define-data-var next-available-proposal-identifier uint u1)
(define-data-var protocol-emergency-pause-status bool false)
(define-data-var total-registered-daos-count uint u0)
(define-data-var total-completed-mergers-count uint u0)

;; UTILITY READ-ONLY FUNCTIONS 

(define-read-only (get-dao-registration-information-by-identifier (dao-unique-identifier uint))
  (map-get? registered-dao-entities-directory { dao-unique-identifier: dao-unique-identifier })
)

(define-read-only (get-merger-proposal-information-by-identifier (merger-proposal-unique-identifier uint))
  (map-get? active-merger-proposals-registry { merger-proposal-unique-identifier: merger-proposal-unique-identifier })
)

(define-read-only (get-member-vote-information-by-identifiers (merger-proposal-unique-identifier uint) (voting-member-principal-address principal))
  (map-get? member-voting-records-history { merger-proposal-unique-identifier: merger-proposal-unique-identifier, voting-member-principal-address: voting-member-principal-address })
)

(define-read-only (get-dao-membership-information-by-identifiers (dao-unique-identifier uint) (member-principal-address principal))
  (map-get? dao-membership-registry-directory { dao-unique-identifier: dao-unique-identifier, member-principal-address: member-principal-address })
)

(define-read-only (get-consolidated-assets-information-by-identifier (merger-proposal-unique-identifier uint))
  (map-get? consolidated-merger-assets-registry { merger-proposal-unique-identifier: merger-proposal-unique-identifier })
)

(define-read-only (check-protocol-emergency-pause-status)
  (var-get protocol-emergency-pause-status)
)

(define-read-only (get-protocol-comprehensive-statistics)
  {
    total-registered-daos-count: (var-get total-registered-daos-count),
    total-completed-mergers-count: (var-get total-completed-mergers-count),
    next-dao-identifier: (var-get next-available-dao-identifier),
    next-proposal-identifier: (var-get next-available-proposal-identifier),
    protocol-paused-status: (var-get protocol-emergency-pause-status)
  }
)

;; VOTING POWER CALCULATION
(define-read-only (calculate-member-voting-power-allocation (dao-unique-identifier uint) (member-principal-address principal))
  (match (get-dao-membership-information-by-identifiers dao-unique-identifier member-principal-address)
    membership-information-details 
    (if (get membership-active-status-flag membership-information-details)
      (get assigned-voting-power-allocation membership-information-details)
      u0
    )
    u0
  )
)

;; PROPOSAL STATUS VALIDATION
(define-read-only (validate-proposal-voting-period-status (merger-proposal-unique-identifier uint))
  (match (get-merger-proposal-information-by-identifier merger-proposal-unique-identifier)
    proposal-information-details
    (and
      (>= stacks-block-height (get voting-commencement-block-height proposal-information-details))
      (<= stacks-block-height (get voting-conclusion-block-height proposal-information-details))
      (not (get execution-completed-status-flag proposal-information-details))
    )
    false
  )
)

;; COMPREHENSIVE PROPOSAL ANALYSIS
(define-read-only (analyze-proposal-outcome-determination (merger-proposal-unique-identifier uint))
  (match (get-merger-proposal-information-by-identifier merger-proposal-unique-identifier)
    proposal-information-details
    (let
      (
        (affirmative-votes-count (get affirmative-vote-count-total proposal-information-details))
        (negative-votes-count (get negative-vote-count-total proposal-information-details))
        (total-cast-votes-sum (+ affirmative-votes-count negative-votes-count))
        (eligible-voting-power-total (get total-eligible-voting-power-weight proposal-information-details))
        (quorum-threshold-requirement-met (>= (* total-cast-votes-sum u100) (* eligible-voting-power-total required-quorum-percentage)))
        (majority-consensus-achievement-status (> affirmative-votes-count negative-votes-count))
        (voting-period-conclusion-status (> stacks-block-height (get voting-conclusion-block-height proposal-information-details)))
      )
      (some {
        proposal-unique-identifier: merger-proposal-unique-identifier,
        voting-currently-active-status: (validate-proposal-voting-period-status merger-proposal-unique-identifier),
        affirmative-vote-tally-count: affirmative-votes-count,
        negative-vote-tally-count: negative-votes-count,
        total-votes-cast-sum: total-cast-votes-sum,
        quorum-requirement-satisfied-flag: quorum-threshold-requirement-met,
        majority-consensus-reached-flag: majority-consensus-achievement-status,
        final-approval-determination-status: (and quorum-threshold-requirement-met majority-consensus-achievement-status voting-period-conclusion-status),
        execution-completion-status: (get execution-completed-status-flag proposal-information-details),
        voting-period-ended-flag: voting-period-conclusion-status
      })
    )
    none
  )
)

;; DAO REGISTRATION AND MANAGEMENT

(define-public (register-new-dao-entity-with-details 
  (organization-display-name (string-ascii 50)) 
  (governance-token-contract-address principal) 
  (initial-treasury-balance-amount uint))
  (let
    (
      (new-dao-unique-identifier (var-get next-available-dao-identifier))
    )
    (asserts! (not (var-get protocol-emergency-pause-status)) ERR-CONTRACT-PAUSED-STATE)
    (asserts! (> (len organization-display-name) u0) ERR-EMPTY-DAO-NAME)
    (asserts! (<= (len organization-display-name) maximum-dao-name-character-length) ERR-INVALID-PROPOSAL-DATA)
    ;; Validate governance token contract is not zero address
    (asserts! (not (is-eq governance-token-contract-address (as-contract tx-sender))) ERR-INVALID-PROPOSAL-DATA)
    ;; Validate initial treasury balance is reasonable (not exceeding a reasonable maximum)
    (asserts! (<= initial-treasury-balance-amount maximum-treasury-balance-limit) ERR-INVALID-PROPOSAL-DATA)
    
    (map-set registered-dao-entities-directory
      { dao-unique-identifier: new-dao-unique-identifier }
      {
        organization-display-name: organization-display-name,
        governance-token-contract-address: governance-token-contract-address,
        current-treasury-balance-amount: initial-treasury-balance-amount,
        active-member-count-total: u0,
        operational-status-flag: true,
        registration-block-height-timestamp: stacks-block-height,
        last-activity-block-timestamp: stacks-block-height
      }
    )
    
    (var-set next-available-dao-identifier (+ new-dao-unique-identifier u1))
    (var-set total-registered-daos-count (+ (var-get total-registered-daos-count) u1))
    (ok new-dao-unique-identifier)
  )
)

(define-public (add-member-to-dao-with-voting-power 
  (dao-unique-identifier uint) 
  (new-member-principal-address principal) 
  (allocated-voting-power-weight uint))
  (let
    (
      (dao-information-details (unwrap! (get-dao-registration-information-by-identifier dao-unique-identifier) ERR-INVALID-DAO-REFERENCE))
    )
    (asserts! (not (var-get protocol-emergency-pause-status)) ERR-CONTRACT-PAUSED-STATE)
    (asserts! (get operational-status-flag dao-information-details) ERR-INACTIVE-DAO-STATE)
    (asserts! (> allocated-voting-power-weight u0) ERR-ZERO-VOTING-POWER)
    ;; Validate member principal is not contract-caller to prevent self-registration abuse
    (asserts! (not (is-eq new-member-principal-address tx-sender)) ERR-UNAUTHORIZED-ACCESS)
    ;; Validate member principal is not zero address equivalent
    (asserts! (not (is-eq new-member-principal-address (as-contract tx-sender))) ERR-INVALID-PROPOSAL-DATA)
    ;; Validate voting power is within reasonable bounds
    (asserts! (<= allocated-voting-power-weight maximum-voting-power-allocation) ERR-INVALID-PROPOSAL-DATA)
    ;; Check if member is already registered
    (asserts! (is-none (get-dao-membership-information-by-identifiers dao-unique-identifier new-member-principal-address)) ERR-DUPLICATE-VOTE-ATTEMPT)
    
    (map-set dao-membership-registry-directory
      { dao-unique-identifier: dao-unique-identifier, member-principal-address: new-member-principal-address }
      {
        assigned-voting-power-allocation: allocated-voting-power-weight,
        membership-start-block-timestamp: stacks-block-height,
        membership-active-status-flag: true,
        last-voting-activity-timestamp: u0
      }
    )
    
    (map-set registered-dao-entities-directory
      { dao-unique-identifier: dao-unique-identifier }
      (merge dao-information-details { 
        active-member-count-total: (+ (get active-member-count-total dao-information-details) u1),
        last-activity-block-timestamp: stacks-block-height
      })
    )
    
    (ok true)
  )
)

;; MERGER PROPOSAL LIFECYCLE

(define-public (create-merger-proposal-between-daos 
  (source-dao-unique-identifier uint) 
  (target-dao-unique-identifier uint) 
  (merged-organization-display-name (string-ascii 50)) 
  (voting-duration-blocks-period uint))
  (let
    (
      (new-proposal-unique-identifier (var-get next-available-proposal-identifier))
      (source-dao-information-details (unwrap! (get-dao-registration-information-by-identifier source-dao-unique-identifier) ERR-INVALID-DAO-REFERENCE))
      (target-dao-information-details (unwrap! (get-dao-registration-information-by-identifier target-dao-unique-identifier) ERR-INVALID-DAO-REFERENCE))
      (voting-start-block-height stacks-block-height)
      (voting-end-block-height (+ stacks-block-height voting-duration-blocks-period))
      (combined-eligible-votes-total (+ (get active-member-count-total source-dao-information-details) (get active-member-count-total target-dao-information-details)))
    )
    (asserts! (not (var-get protocol-emergency-pause-status)) ERR-CONTRACT-PAUSED-STATE)
    (asserts! (not (is-eq source-dao-unique-identifier target-dao-unique-identifier)) ERR-IDENTICAL-DAO-MERGER)
    (asserts! (get operational-status-flag source-dao-information-details) ERR-INACTIVE-DAO-STATE)
    (asserts! (get operational-status-flag target-dao-information-details) ERR-INACTIVE-DAO-STATE)
    (asserts! (and (>= voting-duration-blocks-period minimum-voting-duration-blocks) 
                   (<= voting-duration-blocks-period maximum-voting-duration-blocks)) ERR-INVALID-VOTING-DURATION)
    (asserts! (> (len merged-organization-display-name) u0) ERR-EMPTY-DAO-NAME)
    
    ;; Verify proposer membership in either DAO
    (asserts! 
      (or 
        (is-some (get-dao-membership-information-by-identifiers source-dao-unique-identifier tx-sender))
        (is-some (get-dao-membership-information-by-identifiers target-dao-unique-identifier tx-sender))
      ) 
      ERR-UNAUTHORIZED-ACCESS
    )
    
    (map-set active-merger-proposals-registry
      { merger-proposal-unique-identifier: new-proposal-unique-identifier }
      {
        source-dao-unique-identifier: source-dao-unique-identifier,
        target-dao-unique-identifier: target-dao-unique-identifier,
        proposal-creator-principal-address: tx-sender,
        merged-organization-display-name: merged-organization-display-name,
        voting-commencement-block-height: voting-start-block-height,
        voting-conclusion-block-height: voting-end-block-height,
        affirmative-vote-count-total: u0,
        negative-vote-count-total: u0,
        total-eligible-voting-power-weight: combined-eligible-votes-total,
        execution-completed-status-flag: false,
        approval-status-determination: false,
        proposal-creation-block-timestamp: stacks-block-height
      }
    )
    
    (var-set next-available-proposal-identifier (+ new-proposal-unique-identifier u1))
    (ok new-proposal-unique-identifier)
  )
)

(define-public (submit-merger-vote-with-decision (merger-proposal-unique-identifier uint) (vote-decision-boolean-choice bool))
  (let
    (
      (proposal-information-details (unwrap! (get-merger-proposal-information-by-identifier merger-proposal-unique-identifier) ERR-INVALID-PROPOSAL-DATA))
      (source-dao-identifier (get source-dao-unique-identifier proposal-information-details))
      (target-dao-identifier (get target-dao-unique-identifier proposal-information-details))
      (source-voting-power-allocation (calculate-member-voting-power-allocation source-dao-identifier tx-sender))
      (target-voting-power-allocation (calculate-member-voting-power-allocation target-dao-identifier tx-sender))
      (combined-voting-power-total (+ source-voting-power-allocation target-voting-power-allocation))
      (member-dao-affiliation-identifier (if (> source-voting-power-allocation u0) source-dao-identifier target-dao-identifier))
    )
    (asserts! (not (var-get protocol-emergency-pause-status)) ERR-CONTRACT-PAUSED-STATE)
    (asserts! (validate-proposal-voting-period-status merger-proposal-unique-identifier) ERR-VOTING-PERIOD-EXPIRED)
    (asserts! (> combined-voting-power-total u0) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-none (get-member-vote-information-by-identifiers merger-proposal-unique-identifier tx-sender)) ERR-DUPLICATE-VOTE-ATTEMPT)
    
    (map-set member-voting-records-history
      { merger-proposal-unique-identifier: merger-proposal-unique-identifier, voting-member-principal-address: tx-sender }
      {
        vote-decision-boolean-choice: vote-decision-boolean-choice,
        allocated-voting-power-weight: combined-voting-power-total,
        vote-submission-block-timestamp: stacks-block-height,
        member-dao-affiliation-identifier: member-dao-affiliation-identifier
      }
    )
    
    (let
      (
        (updated-affirmative-votes-count (if vote-decision-boolean-choice 
          (+ (get affirmative-vote-count-total proposal-information-details) combined-voting-power-total) 
          (get affirmative-vote-count-total proposal-information-details)))
        (updated-negative-votes-count (if vote-decision-boolean-choice 
          (get negative-vote-count-total proposal-information-details) 
          (+ (get negative-vote-count-total proposal-information-details) combined-voting-power-total)))
      )
      (map-set active-merger-proposals-registry
        { merger-proposal-unique-identifier: merger-proposal-unique-identifier }
        (merge proposal-information-details {
          affirmative-vote-count-total: updated-affirmative-votes-count,
          negative-vote-count-total: updated-negative-votes-count
        })
      )
    )
    
    ;; Update member's last voting activity
    (map-set dao-membership-registry-directory
      { dao-unique-identifier: member-dao-affiliation-identifier, member-principal-address: tx-sender }
      (merge 
        (unwrap-panic (get-dao-membership-information-by-identifiers member-dao-affiliation-identifier tx-sender))
        { last-voting-activity-timestamp: stacks-block-height }
      )
    )
    
    (ok true)
  )
)

;; MERGER EXECUTION 

(define-public (execute-approved-merger-proposal (merger-proposal-unique-identifier uint))
  (let
    (
      (proposal-information-details (unwrap! (get-merger-proposal-information-by-identifier merger-proposal-unique-identifier) ERR-INVALID-PROPOSAL-DATA))
      (source-dao-information-details (unwrap! (get-dao-registration-information-by-identifier (get source-dao-unique-identifier proposal-information-details)) ERR-INVALID-DAO-REFERENCE))
      (target-dao-information-details (unwrap! (get-dao-registration-information-by-identifier (get target-dao-unique-identifier proposal-information-details)) ERR-INVALID-DAO-REFERENCE))
      (proposal-analysis-results (unwrap! (analyze-proposal-outcome-determination merger-proposal-unique-identifier) ERR-INVALID-PROPOSAL-DATA))
    )
    (asserts! (not (var-get protocol-emergency-pause-status)) ERR-CONTRACT-PAUSED-STATE)
    (asserts! (not (validate-proposal-voting-period-status merger-proposal-unique-identifier)) ERR-VOTING-STILL-ACTIVE)
    (asserts! (not (get execution-completed-status-flag proposal-information-details)) ERR-MERGER-ALREADY-EXECUTED)
    (asserts! (get final-approval-determination-status proposal-analysis-results) ERR-MERGER-NOT-APPROVED)
    
    (let
      (
        (consolidated-treasury-balance-total (+ (get current-treasury-balance-amount source-dao-information-details) 
                                               (get current-treasury-balance-amount target-dao-information-details)))
        (consolidated-members-count-sum (+ (get active-member-count-total source-dao-information-details) 
                                          (get active-member-count-total target-dao-information-details)))
        (new-merged-dao-unique-identifier (var-get next-available-dao-identifier))
      )
      
      ;; Create the new merged DAO entity
      (try! (register-new-dao-entity-with-details 
        (get merged-organization-display-name proposal-information-details) 
        (get governance-token-contract-address source-dao-information-details) 
        consolidated-treasury-balance-total))
      
      ;; Record consolidated asset information
      (map-set consolidated-merger-assets-registry
        { merger-proposal-unique-identifier: merger-proposal-unique-identifier }
        {
          combined-treasury-value-total: consolidated-treasury-balance-total,
          consolidated-member-count-sum: consolidated-members-count-sum,
          new-dao-unique-identifier: new-merged-dao-unique-identifier,
          asset-breakdown-categorization: (list 
            { asset-category-name: "treasury-funds", asset-value-amount: consolidated-treasury-balance-total }
            { asset-category-name: "member-base", asset-value-amount: consolidated-members-count-sum }
          ),
          merger-execution-block-timestamp: stacks-block-height
        }
      )
      
      ;; Deactivate the source and target DAOs
      (map-set registered-dao-entities-directory
        { dao-unique-identifier: (get source-dao-unique-identifier proposal-information-details) }
        (merge source-dao-information-details { operational-status-flag: false, last-activity-block-timestamp: stacks-block-height })
      )
      
      (map-set registered-dao-entities-directory
        { dao-unique-identifier: (get target-dao-unique-identifier proposal-information-details) }
        (merge target-dao-information-details { operational-status-flag: false, last-activity-block-timestamp: stacks-block-height })
      )
      
      ;; Mark proposal as executed and approved
      (map-set active-merger-proposals-registry
        { merger-proposal-unique-identifier: merger-proposal-unique-identifier }
        (merge proposal-information-details { execution-completed-status-flag: true, approval-status-determination: true })
      )
      
      (var-set total-completed-mergers-count (+ (var-get total-completed-mergers-count) u1))
      (ok new-merged-dao-unique-identifier)
    )
  )
)

;; ADMINISTRATIVE FUNCTIONS

(define-public (activate-emergency-pause-protocol)
  (begin
    (asserts! (is-eq tx-sender contract-administrator) ERR-UNAUTHORIZED-ACCESS)
    (var-set protocol-emergency-pause-status true)
    (ok true)
  )
)

(define-public (deactivate-emergency-pause-protocol)
  (begin
    (asserts! (is-eq tx-sender contract-administrator) ERR-UNAUTHORIZED-ACCESS)
    (var-set protocol-emergency-pause-status false)
    (ok true)
  )
)

(define-public (update-dao-treasury-balance-amount (dao-unique-identifier uint) (new-treasury-balance-amount uint))
  (let
    (
      (dao-information-details (unwrap! (get-dao-registration-information-by-identifier dao-unique-identifier) ERR-INVALID-DAO-REFERENCE))
    )
    (asserts! (not (var-get protocol-emergency-pause-status)) ERR-CONTRACT-PAUSED-STATE)
    (asserts! (get operational-status-flag dao-information-details) ERR-INACTIVE-DAO-STATE)
    (asserts! 
      (or 
        (is-eq tx-sender contract-administrator)
        (is-some (get-dao-membership-information-by-identifiers dao-unique-identifier tx-sender))
      ) 
      ERR-UNAUTHORIZED-ACCESS
    )
    
    (map-set registered-dao-entities-directory
      { dao-unique-identifier: dao-unique-identifier }
      (merge dao-information-details { 
        current-treasury-balance-amount: new-treasury-balance-amount,
        last-activity-block-timestamp: stacks-block-height
      })
    )
    
    (ok true)
  )
)

(define-public (deactivate-dao-member-membership (dao-unique-identifier uint) (member-principal-address principal))
  (let
    (
      (dao-information-details (unwrap! (get-dao-registration-information-by-identifier dao-unique-identifier) ERR-INVALID-DAO-REFERENCE))
      (member-information-details (unwrap! (get-dao-membership-information-by-identifiers dao-unique-identifier member-principal-address) ERR-UNAUTHORIZED-ACCESS))
    )
    (asserts! (not (var-get protocol-emergency-pause-status)) ERR-CONTRACT-PAUSED-STATE)
    (asserts! (get operational-status-flag dao-information-details) ERR-INACTIVE-DAO-STATE)
    (asserts! (get membership-active-status-flag member-information-details) ERR-INACTIVE-DAO-STATE)
    (asserts! 
      (or 
        (is-eq tx-sender contract-administrator)
        (is-eq tx-sender member-principal-address)
      ) 
      ERR-UNAUTHORIZED-ACCESS
    )
    
    (map-set dao-membership-registry-directory
      { dao-unique-identifier: dao-unique-identifier, member-principal-address: member-principal-address }
      (merge member-information-details { membership-active-status-flag: false })
    )
    
    (map-set registered-dao-entities-directory
      { dao-unique-identifier: dao-unique-identifier }
      (merge dao-information-details { 
        active-member-count-total: (- (get active-member-count-total dao-information-details) u1),
        last-activity-block-timestamp: stacks-block-height
      })
    )
    
    (ok true)
  )
)