;; Interest Rate Prediction Smart Contract
;; Forecast economic indicators for rewards

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-insufficient-funds (err u101))
(define-constant err-invalid-prediction (err u102))
(define-constant err-market-not-found (err u103))
(define-constant err-market-closed (err u104))
(define-constant err-market-not-resolved (err u105))
(define-constant err-prediction-exists (err u106))
(define-constant err-invalid-resolution (err u107))
(define-constant err-market-already-resolved (err u108))
(define-constant err-rewards-already-claimed (err u109))
(define-constant err-no-reward-available (err u110))

;; Contract configuration
(define-data-var prediction-fee uint u10000000) ;; 10 STX per prediction
(define-data-var contract-balance uint u0)
(define-data-var next-market-id uint u1)
(define-data-var oracle-fee-percentage uint u500) ;; 5% for oracle services

;; Market types
(define-constant market-type-fed-rate "fed-rate")
(define-constant market-type-inflation "inflation") 
(define-constant market-type-gdp-growth "gdp-growth")
(define-constant market-type-unemployment "unemployment")

;; Prediction market structure
(define-map prediction-markets
  { market-id: uint }
  {
    title: (string-ascii 64),
    description: (string-ascii 256),
    market-type: (string-ascii 16),
    target-date: uint, ;; Block height when prediction should be resolved
    creation-block: uint,
    resolution-block: (optional uint),
    actual-value: (optional uint), ;; Stored in basis points (500 = 5.00%)
    min-value: uint, ;; Minimum possible value in basis points
    max-value: uint, ;; Maximum possible value in basis points
    total-pool: uint,
    participants: uint,
    status: (string-ascii 12), ;; "active", "closed", "resolved"
    creator: principal
  }
)

;; User predictions
(define-map user-predictions
  { market-id: uint, predictor: principal }
  {
    predicted-value: uint, ;; Stored in basis points
    confidence: uint, ;; 1-100 confidence level
    stake-amount: uint,
    prediction-block: uint,
    reward-claimed: bool,
    accuracy-score: (optional uint) ;; Calculated after resolution
  }
)

;; User statistics
(define-map user-stats
  { user: principal }
  {
    total-predictions: uint,
    total-staked: uint,
    total-rewards: uint,
    correct-predictions: uint,
    average-accuracy: uint,
    reputation-score: uint,
    total-markets-won: uint
  }
)

;; Market leaderboard for each market
(define-map market-leaderboards
  { market-id: uint, rank: uint }
  {
    predictor: principal,
    accuracy-score: uint,
    reward-amount: uint
  }
)

;; Oracle data feeds (for automated resolution)
(define-map oracle-feeds
  { feed-id: (string-ascii 32) }
  {
    feed-name: (string-ascii 64),
    oracle-address: principal,
    last-update: uint,
    current-value: uint,
    is-active: bool
  }
)

;; Global statistics
(define-data-var total-markets-created uint u0)
(define-data-var total-volume uint u0)
(define-data-var total-rewards-paid uint u0)

;; Helper functions

(define-private (validate-market-type (market-type (string-ascii 16)))
  (or 
    (is-eq market-type market-type-fed-rate)
    (or 
      (is-eq market-type market-type-inflation)
      (or
        (is-eq market-type market-type-gdp-growth)
        (is-eq market-type market-type-unemployment)
      )
    )
  )
)

(define-private (calculate-accuracy-score (predicted-value uint) (actual-value uint) (min-value uint) (max-value uint))
  (let (
    (value-range (- max-value min-value))
    (prediction-error (if (> predicted-value actual-value)
                       (- predicted-value actual-value)
                       (- actual-value predicted-value)))
    (max-possible-error (/ value-range u2))
  )
    (if (> max-possible-error u0)
      (- u10000 (/ (* prediction-error u10000) max-possible-error))
      u10000
    )
  )
)

(define-private (calculate-reward (accuracy-score uint) (total-pool uint) (rank uint))
  (if (>= accuracy-score u8000) ;; Top performers (80%+ accuracy)
    (if (is-eq rank u1)
      (/ (* total-pool u4000) u10000) ;; 40% for 1st place
      (if (is-eq rank u2)
        (/ (* total-pool u2500) u10000) ;; 25% for 2nd place
        (if (is-eq rank u3)
          (/ (* total-pool u1500) u10000) ;; 15% for 3rd place
          (/ (* total-pool u500) u10000)   ;; 5% for others in top tier
        )
      )
    )
    u0 ;; No reward for low accuracy
  )
)

(define-private (update-user-stats (user principal) (stake-amount uint) (reward-amount uint) (accuracy-score uint) (is-winner bool))
  (let ((current-stats (default-to 
    { 
      total-predictions: u0, 
      total-staked: u0, 
      total-rewards: u0, 
      correct-predictions: u0,
      average-accuracy: u0,
      reputation-score: u0,
      total-markets-won: u0
    }
    (map-get? user-stats { user: user })
  )))
    (let (
      (new-total-predictions (+ (get total-predictions current-stats) u1))
      (new-average-accuracy (/ (+ (* (get average-accuracy current-stats) (get total-predictions current-stats)) accuracy-score) new-total-predictions))
    )
      (map-set user-stats 
        { user: user }
        {
          total-predictions: new-total-predictions,
          total-staked: (+ (get total-staked current-stats) stake-amount),
          total-rewards: (+ (get total-rewards current-stats) reward-amount),
          correct-predictions: (+ (get correct-predictions current-stats) (if (>= accuracy-score u8000) u1 u0)),
          average-accuracy: new-average-accuracy,
          reputation-score: (+ (get reputation-score current-stats) (/ accuracy-score u100)),
          total-markets-won: (+ (get total-markets-won current-stats) (if is-winner u1 u0))
        }
      )
    )
  )
)

;; Public functions

;; Create a new prediction market
(define-public (create-market 
  (title (string-ascii 64))
  (description (string-ascii 256))
  (market-type (string-ascii 16))
  (target-date uint)
  (min-value uint)
  (max-value uint)
)
  (let (
    (market-id (var-get next-market-id))
    (current-block stacks-block-height)
  )
    ;; Validation
    (asserts! (validate-market-type market-type) err-invalid-prediction)
    (asserts! (> target-date current-block) err-invalid-prediction)
    (asserts! (< min-value max-value) err-invalid-prediction)
    
    ;; Create market
    (map-set prediction-markets
      { market-id: market-id }
      {
        title: title,
        description: description,
        market-type: market-type,
        target-date: target-date,
        creation-block: current-block,
        resolution-block: none,
        actual-value: none,
        min-value: min-value,
        max-value: max-value,
        total-pool: u0,
        participants: u0,
        status: "active",
        creator: tx-sender
      }
    )
    
    ;; Update contract state
    (var-set next-market-id (+ market-id u1))
    (var-set total-markets-created (+ (var-get total-markets-created) u1))
    
    (ok market-id)
  )
)

;; Submit a prediction
(define-public (submit-prediction (market-id uint) (predicted-value uint) (confidence uint))
  (let (
    (market-data (unwrap! (map-get? prediction-markets { market-id: market-id }) err-market-not-found))
    (stake-amount (var-get prediction-fee))
    (current-block stacks-block-height)
  )
    ;; Validation
    (asserts! (is-eq (get status market-data) "active") err-market-closed)
    (asserts! (< current-block (get target-date market-data)) err-market-closed)
    (asserts! (>= predicted-value (get min-value market-data)) err-invalid-prediction)
    (asserts! (<= predicted-value (get max-value market-data)) err-invalid-prediction)
    (asserts! (and (>= confidence u1) (<= confidence u100)) err-invalid-prediction)
    (asserts! (>= (stx-get-balance tx-sender) stake-amount) err-insufficient-funds)
    (asserts! (is-none (map-get? user-predictions { market-id: market-id, predictor: tx-sender })) err-prediction-exists)
    
    ;; Transfer stake to contract
    (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))
    
    ;; Store prediction
    (map-set user-predictions
      { market-id: market-id, predictor: tx-sender }
      {
        predicted-value: predicted-value,
        confidence: confidence,
        stake-amount: stake-amount,
        prediction-block: current-block,
        reward-claimed: false,
        accuracy-score: none
      }
    )
    
    ;; Update market statistics
    (map-set prediction-markets
      { market-id: market-id }
      (merge market-data {
        total-pool: (+ (get total-pool market-data) stake-amount),
        participants: (+ (get participants market-data) u1)
      })
    )
    
    ;; Update contract state
    (var-set contract-balance (+ (var-get contract-balance) stake-amount))
    (var-set total-volume (+ (var-get total-volume) stake-amount))
    
    (ok true)
  )
)

;; Resolve market (owner or oracle)
(define-public (resolve-market (market-id uint) (actual-value uint))
  (let (
    (market-data (unwrap! (map-get? prediction-markets { market-id: market-id }) err-market-not-found))
    (current-block stacks-block-height)
  )
    ;; Validation
    (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get creator market-data))) err-owner-only)
    (asserts! (>= current-block (get target-date market-data)) err-market-not-resolved)
    (asserts! (is-eq (get status market-data) "active") err-market-already-resolved)
    (asserts! (>= actual-value (get min-value market-data)) err-invalid-resolution)
    (asserts! (<= actual-value (get max-value market-data)) err-invalid-resolution)
    
    ;; Update market with resolution
    (map-set prediction-markets
      { market-id: market-id }
      (merge market-data {
        actual-value: (some actual-value),
        resolution-block: (some current-block),
        status: "resolved"
      })
    )
    
    (ok true)
  )
)

;; Claim rewards after market resolution
(define-public (claim-reward (market-id uint))
  (let (
    (market-data (unwrap! (map-get? prediction-markets { market-id: market-id }) err-market-not-found))
    (prediction-data (unwrap! (map-get? user-predictions { market-id: market-id, predictor: tx-sender }) err-no-reward-available))
    (actual-value (unwrap! (get actual-value market-data) err-market-not-resolved))
  )
    ;; Validation
    (asserts! (is-eq (get status market-data) "resolved") err-market-not-resolved)
    (asserts! (not (get reward-claimed prediction-data)) err-rewards-already-claimed)
    
    ;; Calculate accuracy score
    (let (
      (accuracy-score (calculate-accuracy-score 
        (get predicted-value prediction-data)
        actual-value
        (get min-value market-data)
        (get max-value market-data)
      ))
      (reward-amount (calculate-reward accuracy-score (get total-pool market-data) u1)) ;; Simplified ranking
    )
      ;; Update prediction with accuracy score
      (map-set user-predictions
        { market-id: market-id, predictor: tx-sender }
        (merge prediction-data {
          accuracy-score: (some accuracy-score),
          reward-claimed: true
        })
      )
      
      ;; Pay reward if earned
      (if (> reward-amount u0)
        (begin
          (try! (as-contract (stx-transfer? reward-amount tx-sender tx-sender)))
          (var-set contract-balance (- (var-get contract-balance) reward-amount))
          (var-set total-rewards-paid (+ (var-get total-rewards-paid) reward-amount))
        )
        true
      )
      
      ;; Update user statistics
      (update-user-stats tx-sender (get stake-amount prediction-data) reward-amount accuracy-score (> reward-amount u0))
      
      (ok {
        accuracy-score: accuracy-score,
        reward-amount: reward-amount
      })
    )
  )
)

;; Close market for new predictions
(define-public (close-market (market-id uint))
  (let (
    (market-data (unwrap! (map-get? prediction-markets { market-id: market-id }) err-market-not-found))
  )
    (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get creator market-data))) err-owner-only)
    (asserts! (is-eq (get status market-data) "active") err-market-closed)
    
    (map-set prediction-markets
      { market-id: market-id }
      (merge market-data { status: "closed" })
    )
    
    (ok true)
  )
)

;; Read-only functions

;; Get market details
(define-read-only (get-market (market-id uint))
  (map-get? prediction-markets { market-id: market-id })
)

;; Get user prediction for a market
(define-read-only (get-user-prediction (market-id uint) (user principal))
  (map-get? user-predictions { market-id: market-id, predictor: user })
)

;; Get user statistics
(define-read-only (get-user-stats (user principal))
  (map-get? user-stats { user: user })
)

;; Get contract information
(define-read-only (get-contract-info)
  {
    prediction-fee: (var-get prediction-fee),
    contract-balance: (var-get contract-balance),
    next-market-id: (var-get next-market-id),
    total-markets: (var-get total-markets-created),
    total-volume: (var-get total-volume),
    total-rewards-paid: (var-get total-rewards-paid),
    oracle-fee-percentage: (var-get oracle-fee-percentage)
  }
)

;; Get market by offset (for pagination)
(define-read-only (get-market-by-offset (offset uint))
  (let ((target-id (- (var-get next-market-id) offset)))
    (if (> target-id u0)
      (map-get? prediction-markets { market-id: target-id })
      none
    )
  )
)

;; Check if user can claim reward
(define-read-only (can-claim-reward (market-id uint) (user principal))
  (match (map-get? prediction-markets { market-id: market-id })
    some-market (match (map-get? user-predictions { market-id: market-id, predictor: user })
      some-prediction (and
        (is-eq (get status some-market) "resolved")
        (not (get reward-claimed some-prediction))
        (is-some (get actual-value some-market))
      )
      false
    )
    false
  )
)

;; Calculate potential accuracy score (before resolution)
(define-read-only (calculate-potential-accuracy (market-id uint) (user principal) (hypothetical-actual uint))
  (match (map-get? prediction-markets { market-id: market-id })
    some-market (match (map-get? user-predictions { market-id: market-id, predictor: user })
      some-prediction (some (calculate-accuracy-score 
        (get predicted-value some-prediction)
        hypothetical-actual
        (get min-value some-market)
        (get max-value some-market)
      ))
      none
    )
    none
  )
)

;; Owner-only administrative functions

;; Update prediction fee
(define-public (set-prediction-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set prediction-fee new-fee)
    (ok true)
  )
)

;; Update oracle fee percentage
(define-public (set-oracle-fee-percentage (new-percentage uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-percentage u1000) err-invalid-prediction) ;; Max 10%
    (var-set oracle-fee-percentage new-percentage)
    (ok true)
  )
)

;; Withdraw contract fees
(define-public (withdraw-fees (amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= amount (var-get contract-balance)) err-insufficient-funds)
    (try! (as-contract (stx-transfer? amount tx-sender contract-owner)))
    (var-set contract-balance (- (var-get contract-balance) amount))
    (ok amount)
  )
)

;; Register oracle feed
(define-public (register-oracle-feed (feed-id (string-ascii 32)) (feed-name (string-ascii 64)) (oracle-address principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set oracle-feeds
      { feed-id: feed-id }
      {
        feed-name: feed-name,
        oracle-address: oracle-address,
        last-update: u0,
        current-value: u0,
        is-active: true
      }
    )
    (ok true)
  )
)

;; Emergency market resolution (owner only)
(define-public (emergency-resolve-market (market-id uint) (actual-value uint))
  (let (
    (market-data (unwrap! (map-get? prediction-markets { market-id: market-id }) err-market-not-found))
  )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-eq (get status market-data) "active") err-market-already-resolved)
    
    (map-set prediction-markets
      { market-id: market-id }
      (merge market-data {
        actual-value: (some actual-value),
        resolution-block: (some stacks-block-height),
        status: "resolved"
      })
    )
    
    (ok true)
  )
)

;; Fund contract for rewards
(define-public (fund-contract (amount uint))
  (begin
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (var-set contract-balance (+ (var-get contract-balance) amount))
    (ok amount)
  )
)