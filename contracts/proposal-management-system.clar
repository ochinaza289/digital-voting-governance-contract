;; Proposal Management System Smart Contract
;; Governance proposal creation and execution platform

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u600))
(define-constant ERR_PROPOSAL_NOT_FOUND (err u601))
(define-constant ERR_VOTING_ACTIVE (err u602))
(define-constant ERR_INSUFFICIENT_STAKE (err u603))
(define-constant ERR_ALREADY_VOTED (err u604))
(define-constant ERR_PROPOSAL_EXPIRED (err u605))
(define-constant ERR_EXECUTION_FAILED (err u606))

;; Data Variables
(define-data-var proposal-id-nonce uint u0)
(define-data-var minimum-stake uint u1000000) ;; 1 STX
(define-data-var voting-period uint u1440) ;; ~24 hours
(define-data-var execution-delay uint u144) ;; ~2.4 hours
(define-data-var quorum-threshold uint u30) ;; 30%

;; Maps
(define-map proposals
  { proposal-id: uint }
  {
    title: (string-utf8 256),
    description: (string-utf8 1024),
    proposer: principal,
    creation-block: uint,
    voting-start: uint,
    voting-end: uint,
    execution-block: uint,
    votes-for: uint,
    votes-against: uint,
    total-votes: uint,
    status: (string-ascii 20),
    category: (string-ascii 50),
    stake-amount: uint
  }
)

(define-map proposal-votes
  { proposal-id: uint, voter: principal }
  {
    vote: bool, ;; true = for, false = against
    voting-power: uint,
    vote-block: uint
  }
)

(define-map stakeholder-power
  { stakeholder: principal }
  {
    voting-power: uint,
    delegated-to: (optional principal),
    reputation: uint,
    total-proposals: uint,
    successful-proposals: uint
  }
)

(define-map proposal-execution
  { proposal-id: uint }
  {
    execution-data: (optional (string-utf8 2048)),
    executed: bool,
    execution-block: uint,
    execution-result: (optional (string-utf8 512))
  }
)

;; Read-only functions
(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals { proposal-id: proposal-id })
)

(define-read-only (get-proposal-vote (proposal-id uint) (voter principal))
  (map-get? proposal-votes { proposal-id: proposal-id, voter: voter })
)

(define-read-only (get-stakeholder-power (stakeholder principal))
  (map-get? stakeholder-power { stakeholder: stakeholder })
)

(define-read-only (get-current-proposal-id)
  (var-get proposal-id-nonce)
)

(define-read-only (is-voting-active (proposal-id uint))
  (match (get-proposal proposal-id)
    proposal
      (and 
        (>= block-height (get voting-start proposal))
        (<= block-height (get voting-end proposal))
        (is-eq (get status proposal) "active")
      )
    false
  )
)

(define-read-only (calculate-approval-rate (proposal-id uint))
  (match (get-proposal proposal-id)
    proposal
      (let (
        (total (get total-votes proposal))
        (for-votes (get votes-for proposal))
      )
      (if (> total u0)
        (some (/ (* for-votes u100) total))
        none
      )
      )
    none
  )
)

;; Private functions
(define-private (increment-proposal-id)
  (let (
    (current-id (var-get proposal-id-nonce))
    (new-id (+ current-id u1))
  )
  (var-set proposal-id-nonce new-id)
  new-id
  )
)

(define-private (get-voting-power (voter principal))
  (match (get-stakeholder-power voter)
    stakeholder (get voting-power stakeholder)
    u1 ;; Default voting power
  )
)

;; Public functions
(define-public (register-stakeholder (initial-power uint))
  (begin
  (asserts! (is-none (get-stakeholder-power tx-sender)) (err u607))
  
  (map-set stakeholder-power
    { stakeholder: tx-sender }
    {
      voting-power: initial-power,
      delegated-to: none,
      reputation: u100,
      total-proposals: u0,
      successful-proposals: u0
    }
  )
  
  (ok true)
  )
)

(define-public (create-proposal
  (title (string-utf8 256))
  (description (string-utf8 1024))
  (category (string-ascii 50))
  (execution-data (optional (string-utf8 2048)))
  )
  (let (
    (proposal-id (increment-proposal-id))
    (stake-amount (var-get minimum-stake))
    (voting-start (+ block-height u10))
    (voting-end (+ voting-start (var-get voting-period)))
  )
  (asserts! (>= (stx-get-balance tx-sender) stake-amount) ERR_INSUFFICIENT_STAKE)
  
  ;; Stake tokens
  (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))
  
  ;; Create proposal
  (map-set proposals
    { proposal-id: proposal-id }
    {
      title: title,
      description: description,
      proposer: tx-sender,
      creation-block: block-height,
      voting-start: voting-start,
      voting-end: voting-end,
      execution-block: (+ voting-end (var-get execution-delay)),
      votes-for: u0,
      votes-against: u0,
      total-votes: u0,
      status: "pending",
      category: category,
      stake-amount: stake-amount
    }
  )
  
  ;; Initialize execution data
  (map-set proposal-execution
    { proposal-id: proposal-id }
    {
      execution-data: execution-data,
      executed: false,
      execution-block: u0,
      execution-result: none
    }
  )
  
  ;; Update proposer stats
  (match (get-stakeholder-power tx-sender)
    stakeholder-info
      (map-set stakeholder-power
        { stakeholder: tx-sender }
        (merge stakeholder-info {
          total-proposals: (+ (get total-proposals stakeholder-info) u1)
        })
      )
    false
  )
  
  (ok proposal-id)
  )
)

(define-public (start-voting (proposal-id uint))
  (let (
    (proposal (unwrap! (get-proposal proposal-id) ERR_PROPOSAL_NOT_FOUND))
  )
  (asserts! (or
    (is-eq tx-sender (get proposer proposal))
    (>= block-height (get voting-start proposal))
  ) ERR_NOT_AUTHORIZED)
  (asserts! (is-eq (get status proposal) "pending") ERR_VOTING_ACTIVE)
  
  (map-set proposals
    { proposal-id: proposal-id }
    (merge proposal { status: "active" })
  )
  
  (ok true)
  )
)

(define-public (vote-on-proposal (proposal-id uint) (vote-for bool))
  (let (
    (proposal (unwrap! (get-proposal proposal-id) ERR_PROPOSAL_NOT_FOUND))
    (voter-power (get-voting-power tx-sender))
  )
  (asserts! (is-voting-active proposal-id) ERR_VOTING_ACTIVE)
  (asserts! (is-none (get-proposal-vote proposal-id tx-sender)) ERR_ALREADY_VOTED)
  
  ;; Record vote
  (map-set proposal-votes
    { proposal-id: proposal-id, voter: tx-sender }
    {
      vote: vote-for,
      voting-power: voter-power,
      vote-block: block-height
    }
  )
  
  ;; Update proposal vote counts
  (let (
    (new-for (if vote-for (+ (get votes-for proposal) voter-power) (get votes-for proposal)))
    (new-against (if vote-for (get votes-against proposal) (+ (get votes-against proposal) voter-power)))
    (new-total (+ (get total-votes proposal) voter-power))
  )
  (map-set proposals
    { proposal-id: proposal-id }
    (merge proposal {
      votes-for: new-for,
      votes-against: new-against,
      total-votes: new-total
    })
  )
  )
  
  (ok true)
  )
)

(define-public (finalize-proposal (proposal-id uint))
  (let (
    (proposal (unwrap! (get-proposal proposal-id) ERR_PROPOSAL_NOT_FOUND))
  )
  (asserts! (> block-height (get voting-end proposal)) ERR_VOTING_ACTIVE)
  (asserts! (is-eq (get status proposal) "active") (err u608))
  
  (let (
    (approval-rate (unwrap! (calculate-approval-rate proposal-id) (err u609)))
    (passed (> approval-rate u50))
    (new-status (if passed "approved" "rejected"))
  )
  
  ;; Update proposal status
  (map-set proposals
    { proposal-id: proposal-id }
    (merge proposal { status: new-status })
  )
  
  ;; Return stake if rejected
  (if (not passed)
    (try! (as-contract (stx-transfer? (get stake-amount proposal) tx-sender (get proposer proposal))))
    true
  )
  
  (ok passed)
  )
  )
)

(define-public (execute-proposal (proposal-id uint))
  (let (
    (proposal (unwrap! (get-proposal proposal-id) ERR_PROPOSAL_NOT_FOUND))
    (execution-info (unwrap! (map-get? proposal-execution { proposal-id: proposal-id }) (err u610)))
  )
  (asserts! (is-eq (get status proposal) "approved") ERR_EXECUTION_FAILED)
  (asserts! (>= block-height (get execution-block proposal)) (err u611))
  (asserts! (not (get executed execution-info)) (err u612))
  
  ;; Mark as executed
  (map-set proposal-execution
    { proposal-id: proposal-id }
    (merge execution-info {
      executed: true,
      execution-block: block-height,
      execution-result: (some u"Proposal executed successfully")
    })
  )
  
  ;; Update proposal status
  (map-set proposals
    { proposal-id: proposal-id }
    (merge proposal { status: "executed" })
  )
  
  ;; Update proposer success stats
  (match (get-stakeholder-power (get proposer proposal))
    stakeholder-info
      (map-set stakeholder-power
        { stakeholder: (get proposer proposal) }
        (merge stakeholder-info {
          successful-proposals: (+ (get successful-proposals stakeholder-info) u1),
          reputation: (+ (get reputation stakeholder-info) u10)
        })
      )
    false
  )
  
  (ok true)
  )
)


;; title: proposal-management-system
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

