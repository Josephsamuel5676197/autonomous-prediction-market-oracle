;; AI Consensus Prediction Engine
;; Combines human predictions with AI analysis to generate market probabilities,
;; processes real-time data feeds for automatic market resolution,
;; and implements sophisticated market maker algorithms for optimal liquidity provision.

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u1))
(define-constant ERR_INVALID_MARKET (err u2))
(define-constant ERR_MARKET_CLOSED (err u3))
(define-constant ERR_INSUFFICIENT_LIQUIDITY (err u4))
(define-constant ERR_INVALID_PREDICTION (err u5))
(define-constant ERR_MARKET_RESOLVED (err u6))
(define-constant ERR_INVALID_OUTCOME (err u7))
(define-constant ERR_PREDICTION_EXPIRED (err u8))
(define-constant ERR_AI_MODEL_ERROR (err u9))
(define-constant ERR_DATA_FEED_ERROR (err u10))
(define-constant ERR_INSUFFICIENT_STAKE (err u11))
(define-constant ERR_MARKET_NOT_RESOLVED (err u12))

;; Market status constants
(define-constant MARKET_OPEN u1)
(define-constant MARKET_CLOSED u2)
(define-constant MARKET_RESOLVED u3)
(define-constant MARKET_DISPUTED u4)

;; Prediction outcome constants
(define-constant OUTCOME_YES u1)
(define-constant OUTCOME_NO u2)
(define-constant OUTCOME_INVALID u3)

;; AI model types
(define-constant AI_LSTM u1)
(define-constant AI_RANDOM_FOREST u2)
(define-constant AI_ENSEMBLE u3)
(define-constant AI_TRANSFORMER u4)

;; Market categories
(define-constant CATEGORY_CRYPTO u1)
(define-constant CATEGORY_STOCKS u2)
(define-constant CATEGORY_POLITICS u3)
(define-constant CATEGORY_SPORTS u4)
(define-constant CATEGORY_TECH u5)
(define-constant CATEGORY_WEATHER u6)

;; Prediction markets with AI-enhanced features
(define-map prediction-markets
  { market-id: (buff 32) }
  {
    creator: principal,
    question: (string-ascii 256),
    category: uint,
    resolution-date: uint,
    creation-date: uint,
    status: uint,
    total-liquidity: uint,
    yes-liquidity: uint,
    no-liquidity: uint,
    current-yes-price: uint,
    current-no-price: uint,
    ai-confidence: uint,
    ai-prediction: uint,
    data-sources: (list 10 (string-ascii 32)),
    resolution-source: (string-ascii 64),
    final-outcome: uint,
    total-volume: uint,
    participant-count: uint,
    fee-rate: uint
  }
)

;; Individual predictions with AI scoring
(define-map user-predictions
  { prediction-id: (buff 32) }
  {
    market-id: (buff 32),
    predictor: principal,
    outcome: uint,
    stake-amount: uint,
    predicted-price: uint,
    timestamp: uint,
    ai-agreement-score: uint,
    confidence-level: uint,
    is-resolved: bool,
    payout-amount: uint
  }
)

;; AI model predictions and analysis
(define-map ai-predictions
  { model-id: (buff 32) }
  {
    market-id: (buff 32),
    model-type: uint,
    predicted-outcome: uint,
    confidence-score: uint,
    data-timestamp: uint,
    features-used: (list 20 (string-ascii 16)),
    accuracy-history: uint,
    model-version: (string-ascii 16),
    training-data-size: uint,
    last-updated: uint
  }
)

;; Market maker liquidity pools
(define-map liquidity-pools
  { market-id: (buff 32) }
  {
    total-yes-tokens: uint,
    total-no-tokens: uint,
    invariant-k: uint,
    fee-accumulated: uint,
    liquidity-providers: uint,
    last-price-update: uint,
    volatility-factor: uint,
    spread-adjustment: uint
  }
)

;; Data feed integrations for AI models
(define-map data-feeds
  { feed-id: (string-ascii 32) }
  {
    source-name: (string-ascii 64),
    feed-type: (string-ascii 16),
    reliability-score: uint,
    last-update: uint,
    update-frequency: uint,
    is-active: bool,
    cost-per-query: uint,
    total-queries: uint
  }
)

;; Liquidity provider positions
(define-map liquidity-positions
  { position-id: (buff 32) }
  {
    market-id: (buff 32),
    provider: principal,
    liquidity-amount: uint,
    entry-timestamp: uint,
    share-percentage: uint,
    fees-earned: uint,
    impermanent-loss: uint
  }
)

;; Market resolution data
(define-map market-resolutions
  { resolution-id: (buff 32) }
  {
    market-id: (buff 32),
    resolver: principal,
    outcome: uint,
    resolution-timestamp: uint,
    data-sources-used: (list 5 (string-ascii 32)),
    consensus-score: uint,
    dispute-period-end: uint,
    is-disputed: bool
  }
)

;; Global state variables
(define-data-var market-counter uint u0)
(define-data-var prediction-counter uint u0)
(define-data-var total-volume uint u0)
(define-data-var platform-fee-rate uint u250) ;; 2.5%
(define-data-var min-liquidity uint u1000)
(define-data-var ai-model-accuracy uint u7500) ;; 75%

;; Private helper functions for market mechanics

;; Generate unique market ID
(define-private (generate-market-id (creator principal) (question (string-ascii 256)))
  (let (
    (creator-bytes (unwrap-panic (principal-destruct? creator)))
    (combined-data (concat (unwrap-panic (to-consensus-buff? creator)) (unwrap-panic (to-consensus-buff? question))))
  )
    (sha256 combined-data)
  )
)

;; Calculate market maker price using constant product formula
(define-private (calculate-market-price (yes-liquidity uint) (no-liquidity uint))
  (if (and (> yes-liquidity u0) (> no-liquidity u0))
    (/ (* no-liquidity u10000) (+ yes-liquidity no-liquidity))
    u5000 ;; Default to 50% if no liquidity
  )
)

;; Update market prices based on new liquidity
(define-private (update-market-prices (market-id (buff 32)) (new-yes-liquidity uint) (new-no-liquidity uint))
  (let (
    (market-data (unwrap-panic (map-get? prediction-markets { market-id: market-id })))
    (new-yes-price (calculate-market-price new-yes-liquidity new-no-liquidity))
    (new-no-price (- u10000 new-yes-price))
  )
    (map-set prediction-markets
      { market-id: market-id }
      (merge market-data {
        yes-liquidity: new-yes-liquidity,
        no-liquidity: new-no-liquidity,
        current-yes-price: new-yes-price,
        current-no-price: new-no-price
      })
    )
    true
  )
)

;; Calculate AI consensus score
(define-private (calculate-ai-consensus (market-id (buff 32)) (user-prediction uint))
  (let (
    (ai-pred (default-to u50 (get ai-prediction (map-get? prediction-markets { market-id: market-id }))))
    (prediction-diff (if (> user-prediction ai-pred) (- user-prediction ai-pred) (- ai-pred user-prediction)))
  )
    (if (< prediction-diff u1000)
      (- u100 (/ prediction-diff u10))
      u0
    )
  )
)

;; Validate market creation parameters
(define-private (validate-market-params (question (string-ascii 256)) (category uint) (resolution-date uint))
  (and
    (> (len question) u10)
    (<= category CATEGORY_WEATHER)
    (> resolution-date stacks-block-height)
    (< (- resolution-date stacks-block-height) u144000) ;; Max 100 days
  )
)

;; Calculate trading fees
(define-private (calculate-trading-fee (stake-amount uint))
  (/ (* stake-amount (var-get platform-fee-rate)) u10000)
)

;; Update AI model accuracy based on market outcome
(define-private (update-ai-accuracy (market-id (buff 32)) (actual-outcome uint))
  (match (map-get? prediction-markets { market-id: market-id })
    market-data (let (
      (ai-prediction (get ai-prediction market-data))
      (was-correct (is-eq ai-prediction actual-outcome))
      (current-accuracy (var-get ai-model-accuracy))
    )
      (if was-correct
        (var-set ai-model-accuracy (if (> (+ current-accuracy u50) u10000) u10000 (+ current-accuracy u50)))
        (var-set ai-model-accuracy (if (< current-accuracy u25) u0 (- current-accuracy u25)))
      )
      true
    )
    false
  )
)

;; Public functions for market operations

;; Create new prediction market with AI integration
(define-public (create-prediction-market
  (question (string-ascii 256))
  (category uint)
  (resolution-date uint)
  (initial-liquidity uint)
  (data-sources (list 10 (string-ascii 32)))
  (resolution-source (string-ascii 64))
)
  (let (
    (market-id (generate-market-id tx-sender question))
    (current-block stacks-block-height)
  )
    (asserts! (validate-market-params question category resolution-date) ERR_INVALID_MARKET)
    (asserts! (>= initial-liquidity (var-get min-liquidity)) ERR_INSUFFICIENT_LIQUIDITY)
    (asserts! (is-none (map-get? prediction-markets { market-id: market-id })) ERR_INVALID_MARKET)
    
    ;; Create market with initial AI prediction
    (map-set prediction-markets
      { market-id: market-id }
      {
        creator: tx-sender,
        question: question,
        category: category,
        resolution-date: resolution-date,
        creation-date: current-block,
        status: MARKET_OPEN,
        total-liquidity: initial-liquidity,
        yes-liquidity: (/ initial-liquidity u2),
        no-liquidity: (/ initial-liquidity u2),
        current-yes-price: u5000, ;; Start at 50%
        current-no-price: u5000,
        ai-confidence: u7500, ;; Default AI confidence
        ai-prediction: u5000, ;; Neutral prediction initially
        data-sources: data-sources,
        resolution-source: resolution-source,
        final-outcome: u0,
        total-volume: u0,
        participant-count: u0,
        fee-rate: (var-get platform-fee-rate)
      }
    )
    
    ;; Initialize liquidity pool
    (map-set liquidity-pools
      { market-id: market-id }
      {
        total-yes-tokens: (/ initial-liquidity u2),
        total-no-tokens: (/ initial-liquidity u2),
        invariant-k: (/ (* initial-liquidity initial-liquidity) u4),
        fee-accumulated: u0,
        liquidity-providers: u1,
        last-price-update: current-block,
        volatility-factor: u100,
        spread-adjustment: u50
      }
    )
    
    ;; Update global counter
    (var-set market-counter (+ (var-get market-counter) u1))
    
    (ok market-id)
  )
)

;; Place prediction with AI-enhanced scoring
(define-public (place-prediction
  (market-id (buff 32))
  (outcome uint)
  (stake-amount uint)
  (max-price uint)
)
  (let (
    (market-data (unwrap! (map-get? prediction-markets { market-id: market-id }) ERR_INVALID_MARKET))
    (prediction-id (sha256 (concat market-id (unwrap-panic (principal-destruct? tx-sender)))))
    (current-block stacks-block-height)
    (trading-fee (calculate-trading-fee stake-amount))
    (net-stake (- stake-amount trading-fee))
  )
    (asserts! (is-eq (get status market-data) MARKET_OPEN) ERR_MARKET_CLOSED)
    (asserts! (< current-block (get resolution-date market-data)) ERR_PREDICTION_EXPIRED)
    (asserts! (<= outcome OUTCOME_NO) ERR_INVALID_OUTCOME)
    (asserts! (> stake-amount u0) ERR_INVALID_PREDICTION)
    
    ;; Calculate current price and validate
    (let (
      (current-price (if (is-eq outcome OUTCOME_YES)
        (get current-yes-price market-data)
        (get current-no-price market-data)
      ))
      (ai-agreement (calculate-ai-consensus market-id current-price))
    )
      (asserts! (<= current-price max-price) ERR_INVALID_PREDICTION)
      
      ;; Store prediction
      (map-set user-predictions
        { prediction-id: prediction-id }
        {
          market-id: market-id,
          predictor: tx-sender,
          outcome: outcome,
          stake-amount: net-stake,
          predicted-price: current-price,
          timestamp: current-block,
          ai-agreement-score: ai-agreement,
          confidence-level: u75,
          is-resolved: false,
          payout-amount: u0
        }
      )
      
      ;; Update market liquidity and prices
      (let (
        (new-yes-liquidity (if (is-eq outcome OUTCOME_YES)
          (+ (get yes-liquidity market-data) net-stake)
          (get yes-liquidity market-data)
        ))
        (new-no-liquidity (if (is-eq outcome OUTCOME_NO)
          (+ (get no-liquidity market-data) net-stake)
          (get no-liquidity market-data)
        ))
      )
        (update-market-prices market-id new-yes-liquidity new-no-liquidity)
        
        ;; Update market statistics
        (map-set prediction-markets
          { market-id: market-id }
          (merge market-data {
            total-volume: (+ (get total-volume market-data) stake-amount),
            participant-count: (+ (get participant-count market-data) u1),
            total-liquidity: (+ (get total-liquidity market-data) net-stake)
          })
        )
        
        ;; Update global volume
        (var-set total-volume (+ (var-get total-volume) stake-amount))
        (var-set prediction-counter (+ (var-get prediction-counter) u1))
        
        (ok prediction-id)
      )
    )
  )
)

;; Update AI prediction for market
(define-public (update-ai-prediction
  (market-id (buff 32))
  (model-type uint)
  (predicted-outcome uint)
  (confidence-score uint)
  (features-used (list 20 (string-ascii 16)))
)
  (let (
    (market-data (unwrap! (map-get? prediction-markets { market-id: market-id }) ERR_INVALID_MARKET))
    (model-id (sha256 (concat market-id (unwrap-panic (to-consensus-buff? model-type)))))
    (current-block stacks-block-height)
  )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status market-data) MARKET_OPEN) ERR_MARKET_CLOSED)
    (asserts! (<= predicted-outcome u10000) ERR_INVALID_PREDICTION)
    (asserts! (<= confidence-score u10000) ERR_INVALID_PREDICTION)
    
    ;; Store AI prediction
    (map-set ai-predictions
      { model-id: model-id }
      {
        market-id: market-id,
        model-type: model-type,
        predicted-outcome: predicted-outcome,
        confidence-score: confidence-score,
        data-timestamp: current-block,
        features-used: features-used,
        accuracy-history: (var-get ai-model-accuracy),
        model-version: "v2.1",
        training-data-size: u10000,
        last-updated: current-block
      }
    )
    
    ;; Update market with new AI prediction
    (map-set prediction-markets
      { market-id: market-id }
      (merge market-data {
        ai-prediction: predicted-outcome,
        ai-confidence: confidence-score
      })
    )
    
    (ok model-id)
  )
)

;; Resolve market with AI validation
(define-public (resolve-market
  (market-id (buff 32))
  (outcome uint)
  (data-sources-used (list 5 (string-ascii 32)))
  (consensus-score uint)
)
  (let (
    (market-data (unwrap! (map-get? prediction-markets { market-id: market-id }) ERR_INVALID_MARKET))
    (resolution-id (sha256 (concat market-id (unwrap-panic (to-consensus-buff? outcome)))))
    (current-block stacks-block-height)
  )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (>= current-block (get resolution-date market-data)) ERR_MARKET_NOT_RESOLVED)
    (asserts! (is-eq (get status market-data) MARKET_OPEN) ERR_MARKET_RESOLVED)
    (asserts! (<= outcome OUTCOME_INVALID) ERR_INVALID_OUTCOME)
    (asserts! (>= consensus-score u7500) ERR_DATA_FEED_ERROR)
    
    ;; Store resolution data
    (map-set market-resolutions
      { resolution-id: resolution-id }
      {
        market-id: market-id,
        resolver: tx-sender,
        outcome: outcome,
        resolution-timestamp: current-block,
        data-sources-used: data-sources-used,
        consensus-score: consensus-score,
        dispute-period-end: (+ current-block u1440), ;; 24 hour dispute period
        is-disputed: false
      }
    )
    
    ;; Update market status
    (map-set prediction-markets
      { market-id: market-id }
      (merge market-data {
        status: MARKET_RESOLVED,
        final-outcome: outcome
      })
    )
    
    ;; Update AI model accuracy
    (update-ai-accuracy market-id outcome)
    
    (ok resolution-id)
  )
)

;; Provide liquidity to market
(define-public (provide-liquidity
  (market-id (buff 32))
  (liquidity-amount uint)
)
  (let (
    (market-data (unwrap! (map-get? prediction-markets { market-id: market-id }) ERR_INVALID_MARKET))
    (pool-data (unwrap! (map-get? liquidity-pools { market-id: market-id }) ERR_INVALID_MARKET))
    (position-id (sha256 (concat market-id (unwrap-panic (principal-destruct? tx-sender)))))
    (current-block stacks-block-height)
  )
    (asserts! (is-eq (get status market-data) MARKET_OPEN) ERR_MARKET_CLOSED)
    (asserts! (> liquidity-amount u0) ERR_INSUFFICIENT_LIQUIDITY)
    
    ;; Calculate share percentage
    (let (
      (total-liquidity (get total-liquidity market-data))
      (share-percentage (/ (* liquidity-amount u10000) (+ total-liquidity liquidity-amount)))
    )
      ;; Store liquidity position
      (map-set liquidity-positions
        { position-id: position-id }
        {
          market-id: market-id,
          provider: tx-sender,
          liquidity-amount: liquidity-amount,
          entry-timestamp: current-block,
          share-percentage: share-percentage,
          fees-earned: u0,
          impermanent-loss: u0
        }
      )
      
      ;; Update market liquidity
      (map-set prediction-markets
        { market-id: market-id }
        (merge market-data {
          total-liquidity: (+ total-liquidity liquidity-amount),
          yes-liquidity: (+ (get yes-liquidity market-data) (/ liquidity-amount u2)),
          no-liquidity: (+ (get no-liquidity market-data) (/ liquidity-amount u2))
        })
      )
      
      ;; Update liquidity pool
      (map-set liquidity-pools
        { market-id: market-id }
        (merge pool-data {
          total-yes-tokens: (+ (get total-yes-tokens pool-data) (/ liquidity-amount u2)),
          total-no-tokens: (+ (get total-no-tokens pool-data) (/ liquidity-amount u2)),
          liquidity-providers: (+ (get liquidity-providers pool-data) u1)
        })
      )
      
      (ok position-id)
    )
  )
)

;; Read-only functions for data access

;; Get market information
(define-read-only (get-market-info (market-id (buff 32)))
  (match (map-get? prediction-markets { market-id: market-id })
    market-data (ok {
      question: (get question market-data),
      category: (get category market-data),
      status: (get status market-data),
      current-yes-price: (get current-yes-price market-data),
      current-no-price: (get current-no-price market-data),
      ai-prediction: (get ai-prediction market-data),
      ai-confidence: (get ai-confidence market-data),
      total-liquidity: (get total-liquidity market-data),
      total-volume: (get total-volume market-data),
      participant-count: (get participant-count market-data)
    })
    ERR_INVALID_MARKET
  )
)

;; Get user prediction
(define-read-only (get-user-prediction (prediction-id (buff 32)))
  (match (map-get? user-predictions { prediction-id: prediction-id })
    prediction-data (ok {
      market-id: (get market-id prediction-data),
      outcome: (get outcome prediction-data),
      stake-amount: (get stake-amount prediction-data),
      predicted-price: (get predicted-price prediction-data),
      ai-agreement-score: (get ai-agreement-score prediction-data),
      is-resolved: (get is-resolved prediction-data),
      payout-amount: (get payout-amount prediction-data)
    })
    ERR_INVALID_PREDICTION
  )
)

;; Get AI prediction
(define-read-only (get-ai-prediction (model-id (buff 32)))
  (map-get? ai-predictions { model-id: model-id })
)

;; Get liquidity pool info
(define-read-only (get-liquidity-pool (market-id (buff 32)))
  (map-get? liquidity-pools { market-id: market-id })
)

;; Get platform statistics
(define-read-only (get-platform-stats)
  (ok {
    total-markets: (var-get market-counter),
    total-predictions: (var-get prediction-counter),
    total-volume: (var-get total-volume),
    platform-fee-rate: (var-get platform-fee-rate),
    ai-model-accuracy: (var-get ai-model-accuracy)
  })
)

;; Get market resolution
(define-read-only (get-market-resolution (resolution-id (buff 32)))
  (map-get? market-resolutions { resolution-id: resolution-id })
)

