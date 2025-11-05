(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_INVALID_AMOUNT (err u101))
(define-constant ERR_CAMPAIGN_NOT_FOUND (err u102))
(define-constant ERR_CAMPAIGN_ENDED (err u103))
(define-constant ERR_CAMPAIGN_ACTIVE (err u104))
(define-constant ERR_INSUFFICIENT_FUNDS (err u105))
(define-constant ERR_MILESTONE_NOT_FOUND (err u106))
(define-constant ERR_MILESTONE_COMPLETED (err u107))
(define-constant ERR_INVALID_MILESTONE (err u108))
(define-constant ERR_NOT_INVESTOR (err u109))
(define-constant ERR_ALREADY_VOTED (err u110))
(define-constant ERR_INVALID_RATING (err u111))
(define-constant ERR_ALREADY_RATED (err u112))
(define-constant ERR_CAMPAIGN_NOT_COMPLETED (err u113))

(define-constant ERR_INSURANCE_NOT_FOUND (err u114))
(define-constant ERR_INSURANCE_CLAIM_DENIED (err u115))
(define-constant ERR_INSUFFICIENT_INSURANCE_POOL (err u116))

(define-constant ERR_NO_STREAK (err u117))
(define-constant ERR_REWARD_CLAIMED (err u118))
(define-constant ERR_STREAK_BROKEN (err u119))

(define-constant ERR_REWARD_POOL_NOT_FOUND (err u120))
(define-constant ERR_REWARD_ALREADY_CLAIMED (err u121))

(define-data-var insurance-pool-balance uint u0)
(define-data-var insurance-fee-rate uint u50)

(define-data-var campaign-counter uint u0)
(define-data-var milestone-counter uint u0)

(define-map campaigns
  uint
  {
    creator: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    target-amount: uint,
    raised-amount: uint,
    end-block: uint,
    is-active: bool,
    dividend-rate: uint,
    repayment-blocks: uint
  }
)

(define-map investments
  { campaign-id: uint, investor: principal }
  { amount: uint, timestamp: uint }
)

(define-map milestones
  uint
  {
    campaign-id: uint,
    description: (string-ascii 200),
    required-votes: uint,
    current-votes: uint,
    is-completed: bool,
    reward-percentage: uint
  }
)

(define-map milestone-votes
  { milestone-id: uint, voter: principal }
  bool
)

(define-map campaign-investors
  uint
  (list 100 principal)
)

(define-map user-investments
  principal
  (list 50 uint)
)

(define-map dividend-claims
  { campaign-id: uint, investor: principal }
  { last-claim-block: uint, total-claimed: uint }
)

(define-public (create-campaign (title (string-ascii 100)) (description (string-ascii 500)) (target-amount uint) (duration-blocks uint) (dividend-rate uint) (repayment-blocks uint))
  (let
    (
      (campaign-id (+ (var-get campaign-counter) u1))
      (end-block (+ stacks-block-height duration-blocks))
    )
    (asserts! (> target-amount u0) ERR_INVALID_AMOUNT)
    (asserts! (> duration-blocks u0) ERR_INVALID_AMOUNT)
    (map-set campaigns campaign-id
      {
        creator: tx-sender,
        title: title,
        description: description,
        target-amount: target-amount,
        raised-amount: u0,
        end-block: end-block,
        is-active: true,
        dividend-rate: dividend-rate,
        repayment-blocks: repayment-blocks
      }
    )
    (var-set campaign-counter campaign-id)
    (ok campaign-id)
  )
)

(define-public (invest (campaign-id uint) (amount uint))
  (let
    (
      (campaign (unwrap! (map-get? campaigns campaign-id) ERR_CAMPAIGN_NOT_FOUND))
      (current-investment (default-to { amount: u0, timestamp: u0 } (map-get? investments { campaign-id: campaign-id, investor: tx-sender })))
      (current-investors (default-to (list) (map-get? campaign-investors campaign-id)))
      (user-campaign-list (default-to (list) (map-get? user-investments tx-sender)))
    )
    (asserts! (get is-active campaign) ERR_CAMPAIGN_ENDED)
    (asserts! (< stacks-block-height (get end-block campaign)) ERR_CAMPAIGN_ENDED)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    (map-set investments { campaign-id: campaign-id, investor: tx-sender }
      {
        amount: (+ (get amount current-investment) amount),
        timestamp: stacks-block-height
      }
    )
    
    (map-set campaigns campaign-id
      (merge campaign { raised-amount: (+ (get raised-amount campaign) amount) })
    )
    
    (if (is-none (index-of current-investors tx-sender))
      (begin
        (map-set campaign-investors campaign-id (unwrap! (as-max-len? (append current-investors tx-sender) u100) ERR_INVALID_AMOUNT))
        (map-set user-investments tx-sender (unwrap! (as-max-len? (append user-campaign-list campaign-id) u50) ERR_INVALID_AMOUNT))
      )
      true
    )
    
    (ok true)
  )
)

(define-public (create-milestone (campaign-id uint) (description (string-ascii 200)) (reward-percentage uint))
  (let
    (
      (campaign (unwrap! (map-get? campaigns campaign-id) ERR_CAMPAIGN_NOT_FOUND))
      (milestone-id (+ (var-get milestone-counter) u1))
      (investors (default-to (list) (map-get? campaign-investors campaign-id)))
      (required-votes (/ (len investors) u2))
    )
    (asserts! (is-eq tx-sender (get creator campaign)) ERR_NOT_AUTHORIZED)
    (asserts! (get is-active campaign) ERR_CAMPAIGN_ENDED)
    (asserts! (<= reward-percentage u100) ERR_INVALID_AMOUNT)
    
    (map-set milestones milestone-id
      {
        campaign-id: campaign-id,
        description: description,
        required-votes: (if (> required-votes u0) required-votes u1),
        current-votes: u0,
        is-completed: false,
        reward-percentage: reward-percentage
      }
    )
    
    (var-set milestone-counter milestone-id)
    (ok milestone-id)
  )
)

(define-public (vote-milestone (milestone-id uint))
  (let
    (
      (milestone (unwrap! (map-get? milestones milestone-id) ERR_MILESTONE_NOT_FOUND))
      (campaign-id (get campaign-id milestone))
      (investment (unwrap! (map-get? investments { campaign-id: campaign-id, investor: tx-sender }) ERR_NOT_INVESTOR))
      (has-voted (default-to false (map-get? milestone-votes { milestone-id: milestone-id, voter: tx-sender })))
    )
    (asserts! (not has-voted) ERR_ALREADY_VOTED)
    (asserts! (not (get is-completed milestone)) ERR_MILESTONE_COMPLETED)
    (asserts! (> (get amount investment) u0) ERR_NOT_INVESTOR)
    
    (map-set milestone-votes { milestone-id: milestone-id, voter: tx-sender } true)
    
    (let ((new-votes (+ (get current-votes milestone) u1)))
      (map-set milestones milestone-id
        (merge milestone { current-votes: new-votes })
      )
      
      (if (>= new-votes (get required-votes milestone))
        (map-set milestones milestone-id
          (merge milestone { current-votes: new-votes, is-completed: true })
        )
        true
      )
    )
    
    (ok true)
  )
)

(define-public (claim-dividend (campaign-id uint))
  (let
    (
      (campaign (unwrap! (map-get? campaigns campaign-id) ERR_CAMPAIGN_NOT_FOUND))
      (investment (unwrap! (map-get? investments { campaign-id: campaign-id, investor: tx-sender }) ERR_NOT_INVESTOR))
      (claim-info (default-to { last-claim-block: u0, total-claimed: u0 } (map-get? dividend-claims { campaign-id: campaign-id, investor: tx-sender })))
      (blocks-since-last-claim (- stacks-block-height (get last-claim-block claim-info)))
      (dividend-amount (/ (* (get amount investment) (get dividend-rate campaign) blocks-since-last-claim) u1000000))
    )
    (asserts! (> dividend-amount u0) ERR_INVALID_AMOUNT)
    (asserts! (>= (get raised-amount campaign) (get target-amount campaign)) ERR_INSUFFICIENT_FUNDS)
    
    (try! (as-contract (stx-transfer? dividend-amount tx-sender tx-sender)))
    
    (map-set dividend-claims { campaign-id: campaign-id, investor: tx-sender }
      {
        last-claim-block: stacks-block-height,
        total-claimed: (+ (get total-claimed claim-info) dividend-amount)
      }
    )
    
    (ok dividend-amount)
  )
)

(define-public (withdraw-funds (campaign-id uint))
  (let
    (
      (campaign (unwrap! (map-get? campaigns campaign-id) ERR_CAMPAIGN_NOT_FOUND))
      (withdrawal-amount (get raised-amount campaign))
    )
    (asserts! (is-eq tx-sender (get creator campaign)) ERR_NOT_AUTHORIZED)
    (asserts! (get is-active campaign) ERR_CAMPAIGN_ENDED)
    (asserts! (>= (get raised-amount campaign) (get target-amount campaign)) ERR_INSUFFICIENT_FUNDS)
    
    (try! (as-contract (stx-transfer? withdrawal-amount tx-sender (get creator campaign))))
    
    (map-set campaigns campaign-id
      (merge campaign { is-active: false })
    )
    
    (ok withdrawal-amount)
  )
)

(define-public (refund-investment (campaign-id uint))
  (let
    (
      (campaign (unwrap! (map-get? campaigns campaign-id) ERR_CAMPAIGN_NOT_FOUND))
      (investment (unwrap! (map-get? investments { campaign-id: campaign-id, investor: tx-sender }) ERR_NOT_INVESTOR))
      (refund-amount (get amount investment))
    )
    (asserts! (> stacks-block-height (get end-block campaign)) ERR_CAMPAIGN_ACTIVE)
    (asserts! (< (get raised-amount campaign) (get target-amount campaign)) ERR_INVALID_AMOUNT)
    (asserts! (> refund-amount u0) ERR_INVALID_AMOUNT)
    
    (try! (as-contract (stx-transfer? refund-amount tx-sender tx-sender)))
    
    (map-delete investments { campaign-id: campaign-id, investor: tx-sender })
    
    (ok refund-amount)
  )
)

(define-read-only (get-campaign (campaign-id uint))
  (map-get? campaigns campaign-id)
)

(define-read-only (get-investment (campaign-id uint) (investor principal))
  (map-get? investments { campaign-id: campaign-id, investor: investor })
)

(define-read-only (get-milestone (milestone-id uint))
  (map-get? milestones milestone-id)
)

(define-read-only (get-campaign-investors (campaign-id uint))
  (map-get? campaign-investors campaign-id)
)

(define-read-only (get-user-investments (user principal))
  (map-get? user-investments user)
)

(define-read-only (get-dividend-info (campaign-id uint) (investor principal))
  (map-get? dividend-claims { campaign-id: campaign-id, investor: investor })
)

(define-read-only (calculate-potential-dividend (campaign-id uint) (investor principal))
  (match (map-get? campaigns campaign-id)
    campaign
    (match (map-get? investments { campaign-id: campaign-id, investor: investor })
      investment
      (let
        (
          (claim-info (default-to { last-claim-block: u0, total-claimed: u0 } (map-get? dividend-claims { campaign-id: campaign-id, investor: investor })))
          (blocks-since-last-claim (- stacks-block-height (get last-claim-block claim-info)))
          (dividend-amount (/ (* (get amount investment) (get dividend-rate campaign) blocks-since-last-claim) u1000000))
        )
        (some dividend-amount)
      )
      none
    )
    none
  )
)

(define-read-only (get-campaign-count)
  (var-get campaign-counter)
)

(define-read-only (get-milestone-count)
  (var-get milestone-counter)
)


(define-map campaign-ratings
  { campaign-id: uint, rater: principal }
  { rating: uint, timestamp: uint }
)

(define-map creator-reputation
  principal
  { total-rating: uint, rating-count: uint, average-rating: uint }
)

(define-map campaign-rating-summary
  uint
  { total-rating: uint, rating-count: uint, average-rating: uint }
)

(define-public (rate-campaign (campaign-id uint) (rating uint))
  (let
    (
      (campaign (unwrap! (map-get? campaigns campaign-id) ERR_CAMPAIGN_NOT_FOUND))
      (investment (unwrap! (map-get? investments { campaign-id: campaign-id, investor: tx-sender }) ERR_NOT_INVESTOR))
      (existing-rating (map-get? campaign-ratings { campaign-id: campaign-id, rater: tx-sender }))
      (creator (get creator campaign))
      (current-reputation (default-to { total-rating: u0, rating-count: u0, average-rating: u0 } (map-get? creator-reputation creator)))
      (campaign-summary (default-to { total-rating: u0, rating-count: u0, average-rating: u0 } (map-get? campaign-rating-summary campaign-id)))
    )
    (asserts! (and (>= rating u1) (<= rating u5)) ERR_INVALID_RATING)
    (asserts! (is-none existing-rating) ERR_ALREADY_RATED)
    (asserts! (not (get is-active campaign)) ERR_CAMPAIGN_NOT_COMPLETED)
    
    (map-set campaign-ratings { campaign-id: campaign-id, rater: tx-sender }
      { rating: rating, timestamp: stacks-block-height }
    )
    
    (let
      (
        (new-total-rating (+ (get total-rating current-reputation) rating))
        (new-rating-count (+ (get rating-count current-reputation) u1))
        (new-campaign-total (+ (get total-rating campaign-summary) rating))
        (new-campaign-count (+ (get rating-count campaign-summary) u1))
      )
      (map-set creator-reputation creator
        {
          total-rating: new-total-rating,
          rating-count: new-rating-count,
          average-rating: (/ new-total-rating new-rating-count)
        }
      )
      (map-set campaign-rating-summary campaign-id
        {
          total-rating: new-campaign-total,
          rating-count: new-campaign-count,
          average-rating: (/ new-campaign-total new-campaign-count)
        }
      )
    )
    
    (ok true)
  )
)

(define-read-only (get-creator-reputation (creator principal))
  (map-get? creator-reputation creator)
)

(define-read-only (get-campaign-rating-summary (campaign-id uint))
  (map-get? campaign-rating-summary campaign-id)
)

(define-read-only (get-user-rating (campaign-id uint) (rater principal))
  (map-get? campaign-ratings { campaign-id: campaign-id, rater: rater })
)

(define-map campaign-insurance
  uint
  { 
    pool-contribution: uint,
    coverage-percentage: uint,
    claim-deadline: uint,
    is-covered: bool
  }
)

(define-map investor-insurance-contributions
  { campaign-id: uint, investor: principal }
  { contribution: uint, is-eligible: bool }
)

(define-map insurance-claims
  { campaign-id: uint, investor: principal }
  { claim-amount: uint, claim-block: uint, is-processed: bool }
)

(define-public (contribute-to-insurance (campaign-id uint) (contribution uint))
  (let
    (
      (campaign (unwrap! (map-get? campaigns campaign-id) ERR_CAMPAIGN_NOT_FOUND))
      (investment (unwrap! (map-get? investments { campaign-id: campaign-id, investor: tx-sender }) ERR_NOT_INVESTOR))
      (current-pool (var-get insurance-pool-balance))
      (coverage-amount (/ (* (get amount investment) u80) u100))
    )
    (asserts! (> contribution u0) ERR_INVALID_AMOUNT)
    (asserts! (get is-active campaign) ERR_CAMPAIGN_ENDED)
    
    (try! (stx-transfer? contribution tx-sender (as-contract tx-sender)))
    
    (map-set investor-insurance-contributions { campaign-id: campaign-id, investor: tx-sender }
      { contribution: contribution, is-eligible: true }
    )
    
    (let
      (
        (existing-insurance (default-to { pool-contribution: u0, coverage-percentage: u0, claim-deadline: u0, is-covered: false } (map-get? campaign-insurance campaign-id)))
      )
      (map-set campaign-insurance campaign-id
        {
          pool-contribution: (+ (get pool-contribution existing-insurance) contribution),
          coverage-percentage: u80,
          claim-deadline: (+ (get end-block campaign) u4320),
          is-covered: true
        }
      )
    )
    
    (var-set insurance-pool-balance (+ current-pool contribution))
    (ok true)
  )
)

(define-public (claim-insurance (campaign-id uint))
  (let
    (
      (campaign (unwrap! (map-get? campaigns campaign-id) ERR_CAMPAIGN_NOT_FOUND))
      (investment (unwrap! (map-get? investments { campaign-id: campaign-id, investor: tx-sender }) ERR_NOT_INVESTOR))
      (insurance-info (unwrap! (map-get? campaign-insurance campaign-id) ERR_INSURANCE_NOT_FOUND))
      (insurance-contribution (unwrap! (map-get? investor-insurance-contributions { campaign-id: campaign-id, investor: tx-sender }) ERR_INSURANCE_NOT_FOUND))
      (claim-amount (/ (* (get amount investment) (get coverage-percentage insurance-info)) u100))
      (current-pool (var-get insurance-pool-balance))
    )
    (asserts! (get is-eligible insurance-contribution) ERR_INSURANCE_CLAIM_DENIED)
    (asserts! (not (get is-active campaign)) ERR_CAMPAIGN_ACTIVE)
    (asserts! (< stacks-block-height (get claim-deadline insurance-info)) ERR_CAMPAIGN_ENDED)
    (asserts! (>= current-pool claim-amount) ERR_INSUFFICIENT_INSURANCE_POOL)
    (asserts! (is-none (map-get? insurance-claims { campaign-id: campaign-id, investor: tx-sender })) ERR_ALREADY_VOTED)
    
    (try! (as-contract (stx-transfer? claim-amount tx-sender tx-sender)))
    
    (map-set insurance-claims { campaign-id: campaign-id, investor: tx-sender }
      { claim-amount: claim-amount, claim-block: stacks-block-height, is-processed: true }
    )
    
    (var-set insurance-pool-balance (- current-pool claim-amount))
    (ok claim-amount)
  )
)

(define-read-only (get-insurance-info (campaign-id uint))
  (map-get? campaign-insurance campaign-id)
)

(define-read-only (get-insurance-pool-balance)
  (var-get insurance-pool-balance)
)

(define-read-only (get-investor-insurance (campaign-id uint) (investor principal))
  (map-get? investor-insurance-contributions { campaign-id: campaign-id, investor: investor })
)

(define-map campaign-performance
  uint
  {
    success-score: uint,
    funding-efficiency: uint,
    completion-time: uint,
    investor-count: uint
  }
)

(define-map creator-leaderboard
  principal
  {
    total-score: uint,
    campaign-count: uint,
    success-rate: uint,
    rank-points: uint
  }
)

(define-map performance-rankings
  uint
  principal
)

(define-data-var leaderboard-size uint u0)

(define-public (update-campaign-performance (campaign-id uint))
  (let
    (
      (campaign (unwrap! (map-get? campaigns campaign-id) ERR_CAMPAIGN_NOT_FOUND))
      (investors (default-to (list) (map-get? campaign-investors campaign-id)))
      (rating-summary (default-to { total-rating: u0, rating-count: u0, average-rating: u0 } (map-get? campaign-rating-summary campaign-id)))
      (creator (get creator campaign))
      (funding-rate (/ (* (get raised-amount campaign) u100) (get target-amount campaign)))
      (completion-blocks (- stacks-block-height (- (get end-block campaign) u4320)))
      (investor-count (len investors))
      (base-score (* funding-rate (get average-rating rating-summary)))
      (efficiency-bonus (if (> funding-rate u100) u20 u0))
      (success-score (+ base-score efficiency-bonus))
    )
    (asserts! (not (get is-active campaign)) ERR_CAMPAIGN_ACTIVE)
    
    (map-set campaign-performance campaign-id
      {
        success-score: success-score,
        funding-efficiency: funding-rate,
        completion-time: completion-blocks,
        investor-count: investor-count
      }
    )
    
    (let
      (
        (creator-stats (default-to { total-score: u0, campaign-count: u0, success-rate: u0, rank-points: u0 } (map-get? creator-leaderboard creator)))
        (new-total-score (+ (get total-score creator-stats) success-score))
        (new-campaign-count (+ (get campaign-count creator-stats) u1))
        (new-success-rate (/ (* (get success-rate creator-stats) (get campaign-count creator-stats)) new-campaign-count))
        (rank-points (+ new-total-score (* new-success-rate u5)))
      )
      (map-set creator-leaderboard creator
        {
          total-score: new-total-score,
          campaign-count: new-campaign-count,
          success-rate: new-success-rate,
          rank-points: rank-points
        }
      )
    )
    
    (ok true)
  )
)

(define-read-only (get-campaign-performance (campaign-id uint))
  (map-get? campaign-performance campaign-id)
)

(define-read-only (get-creator-stats (creator principal))
  (map-get? creator-leaderboard creator)
)

(define-read-only (get-top-performers (limit uint))
  (let
    (
      (total-creators (var-get leaderboard-size))
      (result-limit (if (> limit total-creators) total-creators limit))
    )
    (map get-creator-from-rank (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10))
  )
)

(define-read-only (get-creator-from-rank (rank uint))
  (map-get? performance-rankings rank)
)

(define-map investor-streaks
  principal
  {
    current-streak: uint,
    longest-streak: uint,
    last-investment-block: uint,
    total-investments: uint,
    streak-level: uint
  }
)

(define-map streak-rewards
  { investor: principal, level: uint }
  { multiplier: uint, bonus-claimed: bool, unlock-block: uint }
)

(define-public (update-streak (campaign-id uint))
  (let
    (
      (investment (unwrap! (map-get? investments { campaign-id: campaign-id, investor: tx-sender }) ERR_NOT_INVESTOR))
      (streak-data (default-to { current-streak: u0, longest-streak: u0, last-investment-block: u0, total-investments: u0, streak-level: u0 } (map-get? investor-streaks tx-sender)))
      (blocks-since-last (- stacks-block-height (get last-investment-block streak-data)))
      (is-streak-active (< blocks-since-last u4320))
      (new-streak (if (and is-streak-active (> (get current-streak streak-data) u0)) (+ (get current-streak streak-data) u1) u1))
      (new-longest (if (> new-streak (get longest-streak streak-data)) new-streak (get longest-streak streak-data)))
      (new-level (/ new-streak u5))
    )
    (map-set investor-streaks tx-sender
      {
        current-streak: new-streak,
        longest-streak: new-longest,
        last-investment-block: stacks-block-height,
        total-investments: (+ (get total-investments streak-data) u1),
        streak-level: new-level
      }
    )
    
    (if (> new-level (get streak-level streak-data))
      (map-set streak-rewards { investor: tx-sender, level: new-level }
        {
          multiplier: (+ u100 (* new-level u10)),
          bonus-claimed: false,
          unlock-block: stacks-block-height
        }
      )
      true
    )
    (ok new-streak)
  )
)

(define-public (claim-streak-reward (level uint))
  (let
    (
      (reward-data (unwrap! (map-get? streak-rewards { investor: tx-sender, level: level }) ERR_NO_STREAK))
      (streak-info (unwrap! (map-get? investor-streaks tx-sender) ERR_NO_STREAK))
    )
    (asserts! (not (get bonus-claimed reward-data)) ERR_REWARD_CLAIMED)
    (asserts! (>= (get streak-level streak-info) level) ERR_NO_STREAK)
    
    (map-set streak-rewards { investor: tx-sender, level: level }
      (merge reward-data { bonus-claimed: true })
    )
    (ok (get multiplier reward-data))
  )
)

(define-read-only (get-investor-streak (investor principal))
  (map-get? investor-streaks investor)
)

(define-read-only (get-streak-reward (investor principal) (level uint))
  (map-get? streak-rewards { investor: investor, level: level })
)

(define-map milestone-reward-pools
  uint
  {
    total-pool: uint,
    contributor-count: uint,
    is-claimed: bool,
    claim-block: uint
  }
)

(define-map pool-contributions
  { milestone-id: uint, contributor: principal }
  uint
)

(define-public (contribute-to-milestone-pool (milestone-id uint) (amount uint))
  (let
    (
      (milestone (unwrap! (map-get? milestones milestone-id) ERR_MILESTONE_NOT_FOUND))
      (campaign-id (get campaign-id milestone))
      (campaign (unwrap! (map-get? campaigns campaign-id) ERR_CAMPAIGN_NOT_FOUND))
      (current-pool (default-to { total-pool: u0, contributor-count: u0, is-claimed: false, claim-block: u0 } (map-get? milestone-reward-pools milestone-id)))
      (existing-contribution (default-to u0 (map-get? pool-contributions { milestone-id: milestone-id, contributor: tx-sender })))
    )
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (get is-active campaign) ERR_CAMPAIGN_ENDED)
    (asserts! (not (get is-completed milestone)) ERR_MILESTONE_COMPLETED)
    
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    (map-set pool-contributions { milestone-id: milestone-id, contributor: tx-sender }
      (+ existing-contribution amount)
    )
    
    (map-set milestone-reward-pools milestone-id
      {
        total-pool: (+ (get total-pool current-pool) amount),
        contributor-count: (if (is-eq existing-contribution u0) (+ (get contributor-count current-pool) u1) (get contributor-count current-pool)),
        is-claimed: false,
        claim-block: u0
      }
    )
    
    (ok true)
  )
)

(define-public (claim-milestone-reward (milestone-id uint))
  (let
    (
      (milestone (unwrap! (map-get? milestones milestone-id) ERR_MILESTONE_NOT_FOUND))
      (campaign-id (get campaign-id milestone))
      (campaign (unwrap! (map-get? campaigns campaign-id) ERR_CAMPAIGN_NOT_FOUND))
      (pool-data (unwrap! (map-get? milestone-reward-pools milestone-id) ERR_REWARD_POOL_NOT_FOUND))
      (reward-amount (get total-pool pool-data))
    )
    (asserts! (is-eq tx-sender (get creator campaign)) ERR_NOT_AUTHORIZED)
    (asserts! (get is-completed milestone) ERR_INVALID_MILESTONE)
    (asserts! (not (get is-claimed pool-data)) ERR_REWARD_ALREADY_CLAIMED)
    (asserts! (> reward-amount u0) ERR_INVALID_AMOUNT)
    
    (try! (as-contract (stx-transfer? reward-amount tx-sender (get creator campaign))))
    
    (map-set milestone-reward-pools milestone-id
      (merge pool-data { is-claimed: true, claim-block: stacks-block-height })
    )
    
    (ok reward-amount)
  )
)

(define-read-only (get-milestone-pool (milestone-id uint))
  (map-get? milestone-reward-pools milestone-id)
)

(define-read-only (get-pool-contribution (milestone-id uint) (contributor principal))
  (map-get? pool-contributions { milestone-id: milestone-id, contributor: contributor })
)
