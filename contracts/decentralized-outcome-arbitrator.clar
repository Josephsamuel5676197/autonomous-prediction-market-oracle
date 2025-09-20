;; Decentralized Outcome Arbitrator
;; Manages dispute resolution for prediction market outcomes through decentralized jury systems,
;; validates data sources and result authenticity, and ensures fair payout distribution based on verified outcomes.

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u1))
(define-constant ERR_INVALID_DISPUTE (err u2))
(define-constant ERR_DISPUTE_EXPIRED (err u3))
(define-constant ERR_INVALID_JUROR (err u4))
(define-constant ERR_ALREADY_VOTED (err u5))
(define-constant ERR_INSUFFICIENT_STAKE (err u6))
(define-constant ERR_INVALID_OUTCOME (err u7))
(define-constant ERR_MARKET_NOT_DISPUTED (err u8))
(define-constant ERR_JURY_SELECTION_FAILED (err u9))
(define-constant ERR_DATA_SOURCE_UNAVAILABLE (err u10))

;; Dispute status constants
(define-constant DISPUTE_PENDING u1)
(define-constant DISPUTE_VOTING u2)
(define-constant DISPUTE_RESOLVED u3)
(define-constant DISPUTE_APPEALED u4)

;; Jury decision constants
(define-constant DECISION_YES u1)
(define-constant DECISION_NO u2)
(define-constant DECISION_INVALID u3)

;; Market disputes and their resolution data
(define-map market-disputes
  { dispute-id: (buff 32) }
  {
    market-id: (buff 32),
    disputer: principal,
    disputed-outcome: uint,
    proposed-outcome: uint,
    dispute-reason: (string-ascii 128),
    stake-amount: uint,
    created-at: uint,
    voting-deadline: uint,
    status: uint,
    jury-size: uint,
    votes-yes: uint,
    votes-no: uint,
    votes-invalid: uint,
    final-decision: uint
  }
)

;; Jury member registry and qualifications
(define-map jurors
  { juror: principal }
  {
    reputation-score: uint,
    total-cases: uint,
    correct-decisions: uint,
    stake-amount: uint,
    is-active: bool,
    specialties: (list 10 (string-ascii 16)),
    last-activity: uint
  }
)

;; Individual jury votes for disputes
(define-map jury-votes
  { vote-id: (buff 32) }
  {
    dispute-id: (buff 32),
    juror: principal,
    decision: uint,
    reasoning: (string-ascii 256),
    vote-timestamp: uint,
    confidence-level: uint,
    evidence-sources: (list 5 (string-ascii 64))
  }
)

;; Data source validation and reliability tracking
(define-map data-sources
  { source-id: (string-ascii 32) }
  {
    name: (string-ascii 64),
    reliability-score: uint,
    total-validations: uint,
    correct-validations: uint,
    last-update: uint,
    is-verified: bool,
    source-type: (string-ascii 16)
  }
)

;; Appeal process for disputed resolutions
(define-map dispute-appeals
  { appeal-id: (buff 32) }
  {
    dispute-id: (buff 32),
    appellant: principal,
    appeal-reason: (string-ascii 128),
    additional-stake: uint,
    appeal-timestamp: uint,
    is-processed: bool
  }
)

;; Global arbitration statistics
(define-data-var total-disputes uint u0)
(define-data-var total-jurors uint u0)
(define-data-var dispute-fee uint u100) ;; Base fee for disputes
(define-data-var jury-reward-pool uint u0)
(define-data-var min-juror-stake uint u1000)

;; Private helper functions

;; Generate unique dispute ID
(define-private (generate-dispute-id (market-id (buff 32)) (disputer principal))
  (let (
    (disputer-bytes (unwrap-panic (to-consensus-buff? disputer)))
    (timestamp (unwrap-panic (to-consensus-buff? stacks-block-height)))
    (combined-data (concat market-id (concat disputer-bytes timestamp)))
  )
    (sha256 combined-data)
  )
)

;; Validate juror eligibility
(define-private (is-eligible-juror (juror principal))
  (match (map-get? jurors { juror: juror })
    juror-data (and
      (get is-active juror-data)
      (>= (get stake-amount juror-data) (var-get min-juror-stake))
      (>= (get reputation-score juror-data) u50)
    )
    false
  )
)

;; Calculate juror reward based on case complexity and stake
(define-private (calculate-juror-reward (stake-amount uint) (case-complexity uint))
  (let (
    (base-reward (/ stake-amount u10))
    (complexity-bonus (* case-complexity u5))
  )
    (+ base-reward complexity-bonus)
  )
)

;; Update juror reputation based on decision accuracy
(define-private (update-juror-reputation (juror principal) (was-correct bool))
  (match (map-get? jurors { juror: juror })
    juror-data (let (
      (new-total-cases (+ (get total-cases juror-data) u1))
      (new-correct (if was-correct (+ (get correct-decisions juror-data) u1) (get correct-decisions juror-data)))
      (new-reputation (/ (* new-correct u100) new-total-cases))
    )
      (map-set jurors
        { juror: juror }
        (merge juror-data {
          total-cases: new-total-cases,
          correct-decisions: new-correct,
          reputation-score: new-reputation,
          last-activity: stacks-block-height
        })
      )
      true
    )
    false
  )
)

;; Public functions for dispute management

;; Register as a juror in the arbitration system
(define-public (register-juror
  (stake-amount uint)
  (specialties (list 10 (string-ascii 16)))
)
  (let (
    (current-block stacks-block-height)
  )
    (asserts! (>= stake-amount (var-get min-juror-stake)) ERR_INSUFFICIENT_STAKE)
    (asserts! (is-none (map-get? jurors { juror: tx-sender })) ERR_INVALID_JUROR)
    
    ;; Register new juror
    (map-set jurors
      { juror: tx-sender }
      {
        reputation-score: u75, ;; Starting reputation
        total-cases: u0,
        correct-decisions: u0,
        stake-amount: stake-amount,
        is-active: true,
        specialties: specialties,
        last-activity: current-block
      }
    )
    
    ;; Update global counter
    (var-set total-jurors (+ (var-get total-jurors) u1))
    
    (ok true)
  )
)

;; Submit a dispute for market outcome
(define-public (submit-dispute
  (market-id (buff 32))
  (disputed-outcome uint)
  (proposed-outcome uint)
  (dispute-reason (string-ascii 128))
  (stake-amount uint)
)
  (let (
    (dispute-id (generate-dispute-id market-id tx-sender))
    (current-block stacks-block-height)
    (voting-deadline (+ current-block u1440)) ;; 24 hours for voting
  )
    (asserts! (>= stake-amount (var-get dispute-fee)) ERR_INSUFFICIENT_STAKE)
    (asserts! (<= disputed-outcome u3) ERR_INVALID_OUTCOME)
    (asserts! (<= proposed-outcome u3) ERR_INVALID_OUTCOME)
    (asserts! (is-none (map-get? market-disputes { dispute-id: dispute-id })) ERR_INVALID_DISPUTE)
    
    ;; Create dispute record
    (map-set market-disputes
      { dispute-id: dispute-id }
      {
        market-id: market-id,
        disputer: tx-sender,
        disputed-outcome: disputed-outcome,
        proposed-outcome: proposed-outcome,
        dispute-reason: dispute-reason,
        stake-amount: stake-amount,
        created-at: current-block,
        voting-deadline: voting-deadline,
        status: DISPUTE_PENDING,
        jury-size: u5, ;; Default jury size
        votes-yes: u0,
        votes-no: u0,
        votes-invalid: u0,
        final-decision: u0
      }
    )
    
    ;; Update dispute counter
    (var-set total-disputes (+ (var-get total-disputes) u1))
    
    ;; Add to reward pool
    (var-set jury-reward-pool (+ (var-get jury-reward-pool) stake-amount))
    
    (ok dispute-id)
  )
)

;; Cast jury vote on a dispute
(define-public (cast-jury-vote
  (dispute-id (buff 32))
  (decision uint)
  (reasoning (string-ascii 256))
  (confidence-level uint)
  (evidence-sources (list 5 (string-ascii 64)))
)
  (let (
    (dispute-data (unwrap! (map-get? market-disputes { dispute-id: dispute-id }) ERR_INVALID_DISPUTE))
    (vote-id (sha256 (concat dispute-id (unwrap-panic (to-consensus-buff? tx-sender)))))
    (current-block stacks-block-height)
  )
    (asserts! (is-eligible-juror tx-sender) ERR_INVALID_JUROR)
    (asserts! (< current-block (get voting-deadline dispute-data)) ERR_DISPUTE_EXPIRED)
    (asserts! (is-eq (get status dispute-data) DISPUTE_VOTING) ERR_MARKET_NOT_DISPUTED)
    (asserts! (<= decision DECISION_INVALID) ERR_INVALID_OUTCOME)
    (asserts! (is-none (map-get? jury-votes { vote-id: vote-id })) ERR_ALREADY_VOTED)
    
    ;; Record jury vote
    (map-set jury-votes
      { vote-id: vote-id }
      {
        dispute-id: dispute-id,
        juror: tx-sender,
        decision: decision,
        reasoning: reasoning,
        vote-timestamp: current-block,
        confidence-level: confidence-level,
        evidence-sources: evidence-sources
      }
    )
    
    ;; Update vote counts
    (let (
      (updated-dispute (if (is-eq decision DECISION_YES)
        (merge dispute-data { votes-yes: (+ (get votes-yes dispute-data) u1) })
        (if (is-eq decision DECISION_NO)
          (merge dispute-data { votes-no: (+ (get votes-no dispute-data) u1) })
          (merge dispute-data { votes-invalid: (+ (get votes-invalid dispute-data) u1) })
        )
      ))
    )
      (map-set market-disputes { dispute-id: dispute-id } updated-dispute)
      (ok vote-id)
    )
  )
)

;; Resolve dispute based on jury votes
(define-public (resolve-dispute (dispute-id (buff 32)))
  (let (
    (dispute-data (unwrap! (map-get? market-disputes { dispute-id: dispute-id }) ERR_INVALID_DISPUTE))
    (current-block stacks-block-height)
  )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (>= current-block (get voting-deadline dispute-data)) ERR_DISPUTE_EXPIRED)
    (asserts! (is-eq (get status dispute-data) DISPUTE_VOTING) ERR_MARKET_NOT_DISPUTED)
    
    ;; Determine majority decision
    (let (
      (votes-yes (get votes-yes dispute-data))
      (votes-no (get votes-no dispute-data))
      (votes-invalid (get votes-invalid dispute-data))
      (final-decision (if (and (> votes-yes votes-no) (> votes-yes votes-invalid))
        DECISION_YES
        (if (and (> votes-no votes-yes) (> votes-no votes-invalid))
          DECISION_NO
          DECISION_INVALID
        )
      ))
    )
      ;; Update dispute with final decision
      (map-set market-disputes
        { dispute-id: dispute-id }
        (merge dispute-data {
          status: DISPUTE_RESOLVED,
          final-decision: final-decision
        })
      )
      
      (ok final-decision)
    )
  )
)

;; Submit appeal for dispute resolution
(define-public (submit-appeal
  (dispute-id (buff 32))
  (appeal-reason (string-ascii 128))
  (additional-stake uint)
)
  (let (
    (dispute-data (unwrap! (map-get? market-disputes { dispute-id: dispute-id }) ERR_INVALID_DISPUTE))
    (appeal-id (sha256 (concat dispute-id (unwrap-panic (to-consensus-buff? tx-sender)))))
    (current-block stacks-block-height)
  )
    (asserts! (is-eq (get status dispute-data) DISPUTE_RESOLVED) ERR_MARKET_NOT_DISPUTED)
    (asserts! (>= additional-stake (* (var-get dispute-fee) u2)) ERR_INSUFFICIENT_STAKE)
    (asserts! (is-none (map-get? dispute-appeals { appeal-id: appeal-id })) ERR_INVALID_DISPUTE)
    
    ;; Create appeal record
    (map-set dispute-appeals
      { appeal-id: appeal-id }
      {
        dispute-id: dispute-id,
        appellant: tx-sender,
        appeal-reason: appeal-reason,
        additional-stake: additional-stake,
        appeal-timestamp: current-block,
        is-processed: false
      }
    )
    
    ;; Update dispute status
    (map-set market-disputes
      { dispute-id: dispute-id }
      (merge dispute-data { status: DISPUTE_APPEALED })
    )
    
    (ok appeal-id)
  )
)

;; Read-only functions for data access

;; Get dispute information
(define-read-only (get-dispute-info (dispute-id (buff 32)))
  (match (map-get? market-disputes { dispute-id: dispute-id })
    dispute-data (ok {
      market-id: (get market-id dispute-data),
      disputer: (get disputer dispute-data),
      status: (get status dispute-data),
      votes-yes: (get votes-yes dispute-data),
      votes-no: (get votes-no dispute-data),
      votes-invalid: (get votes-invalid dispute-data),
      final-decision: (get final-decision dispute-data),
      voting-deadline: (get voting-deadline dispute-data)
    })
    ERR_INVALID_DISPUTE
  )
)

;; Get juror information
(define-read-only (get-juror-info (juror principal))
  (match (map-get? jurors { juror: juror })
    juror-data (ok {
      reputation-score: (get reputation-score juror-data),
      total-cases: (get total-cases juror-data),
      correct-decisions: (get correct-decisions juror-data),
      is-active: (get is-active juror-data),
      specialties: (get specialties juror-data)
    })
    ERR_INVALID_JUROR
  )
)

;; Get jury vote
(define-read-only (get-jury-vote (vote-id (buff 32)))
  (map-get? jury-votes { vote-id: vote-id })
)

;; Get platform statistics
(define-read-only (get-arbitration-stats)
  (ok {
    total-disputes: (var-get total-disputes),
    total-jurors: (var-get total-jurors),
    dispute-fee: (var-get dispute-fee),
    jury-reward-pool: (var-get jury-reward-pool)
  })
)

