;; DecentralizedBinaryPredictionMarket Smart Contract
;; A trustless prediction market platform for binary outcome events
;; Users can create markets, place bets, and claim winnings based on real-world outcomes

;; Error Constants
(define-constant ERR-OWNER-ONLY-ACCESS (err u100))
(define-constant ERR-MARKET-NOT-FOUND (err u101))
(define-constant ERR-UNAUTHORIZED-ACCESS (err u102))
(define-constant ERR-INVALID-BET-AMOUNT (err u103))
(define-constant ERR-BETTING-PERIOD-CLOSED (err u104))
(define-constant ERR-MARKET-ALREADY-RESOLVED (err u105))
(define-constant ERR-INVALID-OUTCOME-VALUE (err u106))
(define-constant ERR-INSUFFICIENT-USER-BALANCE (err u107))
(define-constant ERR-MARKET-STILL-ACTIVE (err u108))
(define-constant ERR-INVALID-TIME-PARAMETER (err u109))
(define-constant ERR-REWARDS-ALREADY-CLAIMED (err u110))
(define-constant ERR-INVALID-INPUT-DATA (err u111))
(define-constant ERR-INSUFFICIENT-FUNDS (err u112))

;; Contract Configuration
(define-constant contract-owner-address tx-sender)
(define-constant maximum-platform-fee-rate u1000) ;; 10% maximum fee
(define-constant default-market-odds u5000) ;; 50% when no bets exist
(define-constant percentage-multiplier u10000) ;; For percentage calculations
(define-constant minimum-withdrawal-amount u1000) ;; Minimum withdrawal: 1000 microSTX

;; Global State Variables
(define-data-var next-market-identifier uint u0)
(define-data-var platform-commission-rate uint u250) ;; 2.5% (250/10000)
(define-data-var contract-emergency-pause bool false)
(define-data-var total-platform-balance uint u0)

;; Market Data Structure
(define-map prediction-markets
  { market-identifier: uint }
  {
    market-creator: principal,
    market-title: (string-ascii 100),
    market-description: (string-ascii 500),
    betting-end-time: uint,
    outcome-resolution-time: uint,
    is-market-resolved: bool,
    resolved-outcome: (optional bool), ;; true = YES wins, false = NO wins, none = cancelled
    total-yes-betting-amount: uint,
    total-no-betting-amount: uint,
    outcome-resolver-address: principal,
    is-market-active: bool
  }
)

;; User Betting Positions
(define-map user-betting-positions
  { market-identifier: uint, bettor-address: principal }
  {
    yes-position-amount: uint,
    no-position-amount: uint,
    has-claimed-rewards: bool
  }
)

;; Platform Analytics Data
(define-map platform-analytics-data
  { analytics-key: (string-ascii 30) }
  { analytics-value: uint }
)

;; Initialize Platform Analytics
(map-set platform-analytics-data { analytics-key: "total-betting-volume" } { analytics-value: u0 })
(map-set platform-analytics-data { analytics-key: "total-created-markets" } { analytics-value: u0 })
(map-set platform-analytics-data { analytics-key: "total-collected-fees" } { analytics-value: u0 })

;; VALIDATION HELPER FUNCTIONS

;; Validate market description is not empty and within reasonable bounds
(define-private (is-valid-market-description (description (string-ascii 500)))
  (and 
    (> (len description) u0)
    (<= (len description) u500)
  )
)

;; Validate that resolver address is not the contract address itself
(define-private (is-valid-resolver-address (resolver principal))
  (and
    (not (is-eq resolver (as-contract tx-sender)))
    (not (is-eq resolver contract-owner-address))
  )
)

;; Check if withdrawal amount is valid and doesn't exceed available balance
(define-private (is-valid-withdrawal-amount (amount uint))
  (and
    (> amount u0)
    (>= amount minimum-withdrawal-amount)
    (<= amount (stx-get-balance (as-contract tx-sender)))
  )
)

;; READ-ONLY QUERY FUNCTIONS

;; Retrieve specific market information
(define-read-only (get-market-details (market-identifier uint))
  (map-get? prediction-markets { market-identifier: market-identifier })
)

;; Retrieve user's betting position in a market
(define-read-only (get-user-betting-position (market-identifier uint) (bettor-address principal))
  (map-get? user-betting-positions { market-identifier: market-identifier, bettor-address: bettor-address })
)

;; Calculate current market odds for YES outcome (percentage * 100)
(define-read-only (calculate-current-market-odds (market-identifier uint))
  (let (
    (market-information (unwrap! (get-market-details market-identifier) ERR-MARKET-NOT-FOUND))
    (total-yes-bets (get total-yes-betting-amount market-information))
    (total-no-bets (get total-no-betting-amount market-information))
    (combined-betting-pool (+ total-yes-bets total-no-bets))
  )
    (if (is-eq combined-betting-pool u0)
      (ok default-market-odds)
      (ok (/ (* total-no-bets percentage-multiplier) combined-betting-pool))
    )
  )
)

;; Calculate potential winnings for a user
(define-read-only (calculate-potential-user-winnings (market-identifier uint) (bettor-address principal))
  (let (
    (market-information (unwrap! (get-market-details market-identifier) ERR-MARKET-NOT-FOUND))
    (user-position (unwrap! (get-user-betting-position market-identifier bettor-address) ERR-MARKET-NOT-FOUND))
    (total-yes-pool (get total-yes-betting-amount market-information))
    (total-no-pool (get total-no-betting-amount market-information))
    (user-yes-bet (get yes-position-amount user-position))
    (user-no-bet (get no-position-amount user-position))
    (market-outcome (get resolved-outcome market-information))
  )
    (if (get is-market-resolved market-information)
      (if (is-some market-outcome)
        (let ((final-outcome (unwrap-panic market-outcome)))
          (if final-outcome
            ;; YES outcome won - calculate YES position winnings
            (if (> user-yes-bet u0)
              (ok (/ (* user-yes-bet (+ total-yes-pool total-no-pool)) total-yes-pool))
              (ok u0)
            )
            ;; NO outcome won - calculate NO position winnings
            (if (> user-no-bet u0)
              (ok (/ (* user-no-bet (+ total-yes-pool total-no-pool)) total-no-pool))
              (ok u0)
            )
          )
        )
        ;; Market was cancelled - return original bet amounts
        (ok (+ user-yes-bet user-no-bet))
      )
      ;; Market not yet resolved
      (ok u0)
    )
  )
)

;; Get platform analytics information
(define-read-only (get-platform-analytics (analytics-key (string-ascii 30)))
  (map-get? platform-analytics-data { analytics-key: analytics-key })
)

;; Get current blockchain time (using stacks-block-height)
(define-read-only (get-current-block-time)
  stacks-block-height
)

;; Check if contract is in emergency pause mode
(define-read-only (is-contract-in-emergency-pause)
  (var-get contract-emergency-pause)
)

;; Get contract balance for transparency
(define-read-only (get-contract-balance)
  (stx-get-balance (as-contract tx-sender))
)

;; PUBLIC TRANSACTION FUNCTIONS

;; Create a new prediction market
(define-public (create-new-prediction-market 
  (market-title (string-ascii 100))
  (market-description (string-ascii 500))
  (betting-deadline uint)
  (resolution-deadline uint)
  (resolver-address principal)
)
  (let (
    (new-market-id (+ (var-get next-market-identifier) u1))
    (current-block-time stacks-block-height)
  )
    ;; Input validation checks
    (asserts! (not (var-get contract-emergency-pause)) ERR-MARKET-STILL-ACTIVE)
    (asserts! (> betting-deadline current-block-time) ERR-INVALID-TIME-PARAMETER)
    (asserts! (> resolution-deadline betting-deadline) ERR-INVALID-TIME-PARAMETER)
    (asserts! (> (len market-title) u0) ERR-INVALID-BET-AMOUNT)
    
    ;; Validate market description using helper function
    (asserts! (is-valid-market-description market-description) ERR-INVALID-INPUT-DATA)
    
    ;; Validate resolver address using helper function
    (asserts! (is-valid-resolver-address resolver-address) ERR-INVALID-INPUT-DATA)
    
    ;; Store new market data
    (map-set prediction-markets
      { market-identifier: new-market-id }
      {
        market-creator: tx-sender,
        market-title: market-title,
        market-description: market-description,
        betting-end-time: betting-deadline,
        outcome-resolution-time: resolution-deadline,
        is-market-resolved: false,
        resolved-outcome: none,
        total-yes-betting-amount: u0,
        total-no-betting-amount: u0,
        outcome-resolver-address: resolver-address,
        is-market-active: true
      }
    )
    
    ;; Update global counters
    (var-set next-market-identifier new-market-id)
    (increment-platform-analytics "total-created-markets" u1)
    
    (ok new-market-id)
  )
)

;; Place a betting position on a market outcome
(define-public (place-market-bet (market-identifier uint) (betting-on-yes-outcome bool) (bet-amount uint))
  (let (
    (market-information (unwrap! (get-market-details market-identifier) ERR-MARKET-NOT-FOUND))
    (existing-user-position (default-to 
      { yes-position-amount: u0, no-position-amount: u0, has-claimed-rewards: false }
      (get-user-betting-position market-identifier tx-sender)
    ))
    (current-block-time stacks-block-height)
  )
    ;; Comprehensive validation checks
    (asserts! (not (var-get contract-emergency-pause)) ERR-MARKET-STILL-ACTIVE)
    (asserts! (> bet-amount u0) ERR-INVALID-BET-AMOUNT)
    (asserts! (get is-market-active market-information) ERR-BETTING-PERIOD-CLOSED)
    (asserts! (not (get is-market-resolved market-information)) ERR-MARKET-ALREADY-RESOLVED)
    (asserts! (< current-block-time (get betting-end-time market-information)) ERR-BETTING-PERIOD-CLOSED)
    
    ;; Transfer betting amount to contract custody
    (try! (stx-transfer? bet-amount tx-sender (as-contract tx-sender)))
    
    ;; Update market pools and user position based on bet choice
    (if betting-on-yes-outcome
      (begin
        (update-market-yes-pool market-identifier market-information bet-amount)
        (update-user-yes-position market-identifier existing-user-position bet-amount)
      )
      (begin
        (update-market-no-pool market-identifier market-information bet-amount)
        (update-user-no-position market-identifier existing-user-position bet-amount)
      )
    )
    
    ;; Track total platform betting volume
    (increment-platform-analytics "total-betting-volume" bet-amount)
    
    (ok true)
  )
)

;; Resolve market outcome (only authorized resolver)
(define-public (resolve-market-outcome (market-identifier uint) (final-outcome (optional bool)))
  (let (
    (market-information (unwrap! (get-market-details market-identifier) ERR-MARKET-NOT-FOUND))
    (current-block-time stacks-block-height)
  )
    ;; Authorization and timing validation
    (asserts! (is-eq tx-sender (get outcome-resolver-address market-information)) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (not (get is-market-resolved market-information)) ERR-MARKET-ALREADY-RESOLVED)
    (asserts! (>= current-block-time (get outcome-resolution-time market-information)) ERR-MARKET-STILL-ACTIVE)
    
    ;; Record market resolution
    (map-set prediction-markets
      { market-identifier: market-identifier }
      (merge market-information {
        is-market-resolved: true,
        resolved-outcome: final-outcome
      })
    )
    
    (ok true)
  )
)

;; Claim betting rewards from resolved market
(define-public (claim-betting-rewards (market-identifier uint))
  (let (
    (market-information (unwrap! (get-market-details market-identifier) ERR-MARKET-NOT-FOUND))
    (user-position (unwrap! (get-user-betting-position market-identifier tx-sender) ERR-MARKET-NOT-FOUND))
    (calculated-winnings (unwrap! (calculate-potential-user-winnings market-identifier tx-sender) ERR-MARKET-NOT-FOUND))
  )
    ;; Validation for claiming eligibility
    (asserts! (get is-market-resolved market-information) ERR-MARKET-STILL-ACTIVE)
    (asserts! (not (get has-claimed-rewards user-position)) ERR-REWARDS-ALREADY-CLAIMED)
    (asserts! (> calculated-winnings u0) ERR-INVALID-BET-AMOUNT)
    
    ;; Calculate platform commission and net payout
    (let (
      (platform-commission (/ (* calculated-winnings (var-get platform-commission-rate)) percentage-multiplier))
      (net-user-payout (- calculated-winnings platform-commission))
    )
      ;; Verify contract has sufficient balance
      (asserts! (>= (stx-get-balance (as-contract tx-sender)) net-user-payout) ERR-INSUFFICIENT-FUNDS)
      
      ;; Transfer net winnings to user
      (try! (as-contract (stx-transfer? net-user-payout tx-sender tx-sender)))
      
      ;; Mark rewards as claimed
      (map-set user-betting-positions
        { market-identifier: market-identifier, bettor-address: tx-sender }
        (merge user-position { has-claimed-rewards: true })
      )
      
      ;; Track collected platform fees
      (increment-platform-analytics "total-collected-fees" platform-commission)
      
      (ok net-user-payout)
    )
  )
)

;; Deactivate market early (creator or owner only)
(define-public (deactivate-market-early (market-identifier uint))
  (let (
    (market-information (unwrap! (get-market-details market-identifier) ERR-MARKET-NOT-FOUND))
  )
    ;; Authorization check
    (asserts! (or 
      (is-eq tx-sender (get market-creator market-information))
      (is-eq tx-sender contract-owner-address)
    ) ERR-UNAUTHORIZED-ACCESS)
    
    ;; Market state validation
    (asserts! (get is-market-active market-information) ERR-BETTING-PERIOD-CLOSED)
    (asserts! (not (get is-market-resolved market-information)) ERR-MARKET-ALREADY-RESOLVED)
    
    ;; Deactivate the market
    (map-set prediction-markets
      { market-identifier: market-identifier }
      (merge market-information { is-market-active: false })
    )
    
    (ok true)
  )
)

;; ADMINISTRATIVE FUNCTIONS

;; Update platform commission rate (owner only)
(define-public (update-platform-commission-rate (new-commission-rate uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner-address) ERR-OWNER-ONLY-ACCESS)
    (asserts! (<= new-commission-rate maximum-platform-fee-rate) ERR-INVALID-BET-AMOUNT)
    (var-set platform-commission-rate new-commission-rate)
    (ok true)
  )
)

;; Withdraw collected platform fees (owner only) - FIXED VERSION
(define-public (withdraw-platform-fees (withdrawal-amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner-address) ERR-OWNER-ONLY-ACCESS)
    
    ;; Validate withdrawal amount using helper function
    (asserts! (is-valid-withdrawal-amount withdrawal-amount) ERR-INVALID-BET-AMOUNT)
    
    ;; Ensure contract has sufficient balance for withdrawal
    (asserts! (>= (stx-get-balance (as-contract tx-sender)) withdrawal-amount) ERR-INSUFFICIENT-FUNDS)
    
    ;; Perform the withdrawal
    (try! (as-contract (stx-transfer? withdrawal-amount tx-sender contract-owner-address)))
    
    (ok withdrawal-amount)
  )
)

;; Toggle emergency pause mode (owner only)
(define-public (toggle-emergency-pause-mode (pause-status bool))
  (begin
    (asserts! (is-eq tx-sender contract-owner-address) ERR-OWNER-ONLY-ACCESS)
    (var-set contract-emergency-pause pause-status)
    (ok pause-status)
  )
)

;; PRIVATE HELPER FUNCTIONS

;; Update YES betting pool for a market
(define-private (update-market-yes-pool (market-identifier uint) (market-info (tuple (market-creator principal) (market-title (string-ascii 100)) (market-description (string-ascii 500)) (betting-end-time uint) (outcome-resolution-time uint) (is-market-resolved bool) (resolved-outcome (optional bool)) (total-yes-betting-amount uint) (total-no-betting-amount uint) (outcome-resolver-address principal) (is-market-active bool))) (additional-amount uint))
  (map-set prediction-markets
    { market-identifier: market-identifier }
    (merge market-info { 
      total-yes-betting-amount: (+ (get total-yes-betting-amount market-info) additional-amount)
    })
  )
)

;; Update NO betting pool for a market
(define-private (update-market-no-pool (market-identifier uint) (market-info (tuple (market-creator principal) (market-title (string-ascii 100)) (market-description (string-ascii 500)) (betting-end-time uint) (outcome-resolution-time uint) (is-market-resolved bool) (resolved-outcome (optional bool)) (total-yes-betting-amount uint) (total-no-betting-amount uint) (outcome-resolver-address principal) (is-market-active bool))) (additional-amount uint))
  (map-set prediction-markets
    { market-identifier: market-identifier }
    (merge market-info { 
      total-no-betting-amount: (+ (get total-no-betting-amount market-info) additional-amount)
    })
  )
)

;; Update user's YES position
(define-private (update-user-yes-position (market-identifier uint) (current-position (tuple (yes-position-amount uint) (no-position-amount uint) (has-claimed-rewards bool))) (additional-amount uint))
  (map-set user-betting-positions
    { market-identifier: market-identifier, bettor-address: tx-sender }
    (merge current-position { 
      yes-position-amount: (+ (get yes-position-amount current-position) additional-amount)
    })
  )
)

;; Update user's NO position
(define-private (update-user-no-position (market-identifier uint) (current-position (tuple (yes-position-amount uint) (no-position-amount uint) (has-claimed-rewards bool))) (additional-amount uint))
  (map-set user-betting-positions
    { market-identifier: market-identifier, bettor-address: tx-sender }
    (merge current-position { 
      no-position-amount: (+ (get no-position-amount current-position) additional-amount)
    })
  )
)

;; Increment platform analytics counter
(define-private (increment-platform-analytics (analytics-key (string-ascii 30)) (increment-value uint))
  (let (
    (current-analytics-value (get analytics-value 
      (default-to { analytics-value: u0 } (get-platform-analytics analytics-key))
    ))
  )
    (map-set platform-analytics-data 
      { analytics-key: analytics-key }
      { analytics-value: (+ current-analytics-value increment-value) }
    )
  )
)