(define-fungible-token crypto-etf-token)

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-token-owner (err u101))
(define-constant err-insufficient-balance (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-mint-failed (err u104))
(define-constant err-burn-failed (err u105))
(define-constant err-transfer-failed (err u106))
(define-constant err-invalid-token (err u107))
(define-constant err-basket-empty (err u108))
(define-constant err-invalid-ratio (err u109))
(define-constant err-calculation-overflow (err u110))
(define-constant err-no-yield-available (err u111))
(define-constant err-yield-already-claimed (err u112))
(define-constant err-invalid-yield-amount (err u113))
(define-constant err-insufficient-stake (err u114))
(define-constant err-stake-locked (err u115))
(define-constant err-invalid-stake-duration (err u116))
(define-constant err-stake-not-found (err u117))
(define-constant err-rebalance-not-needed (err u118))
(define-constant err-invalid-rebalance-threshold (err u119))
(define-constant err-rebalance-in-progress (err u120))
(define-constant err-insufficient-allowance (err u121))

(define-map basket-tokens 
  { token-id: uint } 
  { 
    token-contract: principal,
    weight: uint,
    active: bool 
  })

(define-map user-deposits 
  { user: principal, token-id: uint } 
  { amount: uint })

(define-map allowances
  { owner: principal, spender: principal }
  { amount: uint })

(define-map yield-pools
  { pool-id: uint }
  {
    total-yield: uint,
    yield-per-token: uint,
    last-update-block: uint,
    active: bool
  })

(define-map user-yield-claims
  { user: principal, pool-id: uint }
  {
    claimed-amount: uint,
    last-claim-block: uint,
    yield-debt: uint
  })

(define-map staking-tiers
  { tier-id: uint }
  {
    duration-blocks: uint,
    reward-multiplier: uint,
    penalty-rate: uint,
    active: bool
  })

(define-map user-stakes
  { user: principal, stake-id: uint }
  {
    amount: uint,
    tier-id: uint,
    start-block: uint,
    end-block: uint,
    claimed-rewards: uint,
    active: bool
  })

(define-map rebalance-history
  { rebalance-id: uint }
  {
    block-height: uint,
    total-value: uint,
    drift-percentage: uint,
    tokens-adjusted: uint,
    executor: principal
  })

(define-map target-weights
  { token-id: uint }
  {
    target-weight: uint,
    current-weight: uint,
    last-rebalance-block: uint
  })

(define-data-var basket-count uint u0)
(define-data-var total-weight uint u0)
(define-data-var management-fee uint u50)
(define-data-var min-mint-amount uint u1000000)
(define-data-var contract-active bool true)
(define-data-var yield-pool-count uint u0)
(define-data-var total-distributed-yield uint u0)
(define-data-var yield-distribution-rate uint u100)
(define-data-var staking-tier-count uint u0)
(define-data-var total-staked-amount uint u0)
(define-data-var user-stake-counter uint u0)
(define-data-var base-staking-reward-rate uint u200)
(define-data-var rebalance-threshold uint u500)
(define-data-var rebalance-count uint u0)
(define-data-var last-rebalance-block uint u0)
(define-data-var min-rebalance-interval uint u1440)

(define-read-only (get-name)
  (ok "Crypto ETF Token"))

(define-read-only (get-symbol)
  (ok "CETF"))

(define-read-only (get-decimals)
  (ok u6))

(define-read-only (get-balance (who principal))
  (ok (ft-get-balance crypto-etf-token who)))

(define-read-only (get-total-supply)
  (ok (ft-get-supply crypto-etf-token)))

(define-read-only (get-token-uri)
  (ok (some "https://crypto-etf-token.com/metadata.json")))

(define-read-only (get-basket-token (token-id uint))
  (map-get? basket-tokens { token-id: token-id }))

(define-read-only (get-basket-count)
  (ok (var-get basket-count)))

(define-read-only (get-total-weight)
  (ok (var-get total-weight)))

(define-read-only (get-user-deposit (user principal) (token-id uint))
  (default-to u0 (get amount (map-get? user-deposits { user: user, token-id: token-id }))))

(define-read-only (get-management-fee)
  (ok (var-get management-fee)))

(define-read-only (get-min-mint-amount)
  (ok (var-get min-mint-amount)))

(define-read-only (is-contract-active)
  (ok (var-get contract-active)))

(define-read-only (calculate-etf-amount (base-amount uint))
  (ok base-amount))

(define-private (sum-amounts (amounts (list 10 uint)))
  (fold + amounts u0))

(define-private (validate-token-at-index (token-id uint))
  (let ((token-info (map-get? basket-tokens { token-id: token-id })))
    (and (is-some token-info) (get active (unwrap-panic token-info)))))

(define-private (record-deposit (user principal) (token-id uint) (amount uint))
  (let ((current-deposit (get-user-deposit user token-id)))
    (map-set user-deposits 
      { user: user, token-id: token-id }
      { amount: (+ current-deposit amount) })
    true))

(define-private (record-withdrawal (user principal) (token-id uint) (amount uint))
  (let ((current-deposit (get-user-deposit user token-id)))
    (if (>= current-deposit amount)
        (begin
          (map-set user-deposits 
            { user: user, token-id: token-id }
            { amount: (- current-deposit amount) })
          true)
        false)))

(define-public (add-basket-token (token-contract principal) (weight uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> weight u0) err-invalid-ratio)
    (asserts! (var-get contract-active) err-mint-failed)
    (let ((token-id (var-get basket-count)))
      (map-set basket-tokens 
        { token-id: token-id }
        { 
          token-contract: token-contract,
          weight: weight,
          active: true 
        })
      (var-set basket-count (+ token-id u1))
      (var-set total-weight (+ (var-get total-weight) weight))
      (ok token-id))))

(define-public (remove-basket-token (token-id uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (let ((token-info (unwrap! (map-get? basket-tokens { token-id: token-id }) err-invalid-token)))
      (asserts! (get active token-info) err-invalid-token)
      (map-set basket-tokens 
        { token-id: token-id }
        (merge token-info { active: false }))
      (var-set total-weight (- (var-get total-weight) (get weight token-info)))
      (ok true))))

(define-public (mint-etf (amounts (list 10 uint)))
  (begin
    (asserts! (var-get contract-active) err-mint-failed)
    (asserts! (> (var-get basket-count) u0) err-basket-empty)
    (let ((etf-amount (sum-amounts amounts)))
      (asserts! (>= etf-amount (var-get min-mint-amount)) err-invalid-amount)
      (asserts! (process-mint-deposits amounts) err-mint-failed)
      (try! (ft-mint? crypto-etf-token etf-amount tx-sender))
      (ok etf-amount))))

(define-private (process-mint-deposits (amounts (list 10 uint)))
  (and
    (validate-and-record-deposit u0 amounts)
    (validate-and-record-deposit u1 amounts)
    (validate-and-record-deposit u2 amounts)
    (validate-and-record-deposit u3 amounts)
    (validate-and-record-deposit u4 amounts)
    (validate-and-record-deposit u5 amounts)
    (validate-and-record-deposit u6 amounts)
    (validate-and-record-deposit u7 amounts)
    (validate-and-record-deposit u8 amounts)
    (validate-and-record-deposit u9 amounts)))

(define-private (validate-and-record-deposit (index uint) (amounts (list 10 uint)))
  (let ((amount (default-to u0 (element-at amounts index))))
    (if (> amount u0)
        (if (validate-token-at-index index)
            (record-deposit tx-sender index amount)
            false)
        true)))

(define-public (redeem-etf (etf-amount uint))
  (begin
    (asserts! (var-get contract-active) err-burn-failed)
    (asserts! (> etf-amount u0) err-invalid-amount)
    (asserts! (>= (ft-get-balance crypto-etf-token tx-sender) etf-amount) err-insufficient-balance)
    (try! (ft-burn? crypto-etf-token etf-amount tx-sender))
    (asserts! (process-redemptions etf-amount) err-burn-failed)
    (ok true)))

(define-private (process-redemptions (etf-amount uint))
  (and
    (process-single-redemption etf-amount u0)
    (process-single-redemption etf-amount u1)
    (process-single-redemption etf-amount u2)
    (process-single-redemption etf-amount u3)
    (process-single-redemption etf-amount u4)
    (process-single-redemption etf-amount u5)
    (process-single-redemption etf-amount u6)
    (process-single-redemption etf-amount u7)
    (process-single-redemption etf-amount u8)
    (process-single-redemption etf-amount u9)))

(define-private (process-single-redemption (etf-amount uint) (token-id uint))
  (if (validate-token-at-index token-id)
      (let ((total-supply (ft-get-supply crypto-etf-token))
            (user-deposit (get-user-deposit tx-sender token-id)))
        (if (and (> total-supply u0) (> user-deposit u0))
            (let ((redemption-amount (/ (* etf-amount user-deposit) (+ total-supply etf-amount))))
              (record-withdrawal tx-sender token-id redemption-amount))
            true))
      true))

(define-public (transfer (amount uint) (sender principal) (recipient principal) (memo (optional (buff 34))))
  (begin
    (asserts! (or (is-eq tx-sender sender) (is-eq contract-caller sender)) err-not-token-owner)
    (asserts! (var-get contract-active) err-transfer-failed)
    (ft-transfer? crypto-etf-token amount sender recipient)))

(define-read-only (get-allowance (owner principal) (spender principal))
  (default-to u0 (get amount (map-get? allowances { owner: owner, spender: spender }))))

(define-public (approve (spender principal) (amount uint))
  (begin
    (map-set allowances { owner: tx-sender, spender: spender } { amount: amount })
    (ok true)))

(define-public (transfer-from (amount uint) (owner principal) (recipient principal))
  (begin
    (asserts! (var-get contract-active) err-transfer-failed)
    (asserts! (> amount u0) err-invalid-amount)
    (let ((current-allowance (default-to u0 (get amount (map-get? allowances { owner: owner, spender: tx-sender }))))
          (owner-balance (ft-get-balance crypto-etf-token owner)))
      (asserts! (>= current-allowance amount) err-insufficient-allowance)
      (asserts! (>= owner-balance amount) err-insufficient-balance)
      (map-set allowances { owner: owner, spender: tx-sender } { amount: (- current-allowance amount) })
      (ft-transfer? crypto-etf-token amount owner recipient))))

(define-private (sum-amounts-from-transfers (t (tuple (to principal) (amount uint))) (acc uint))
  (+ acc (get amount t)))

(define-public (batch-transfer (transfers (list 10 (tuple (to principal) (amount uint)))))
  (begin
    (asserts! (var-get contract-active) err-transfer-failed)
    (let ((total-requested (fold sum-amounts-from-transfers transfers u0))
          (sender-balance (ft-get-balance crypto-etf-token tx-sender))
          (t0 (element-at transfers u0))
          (t1 (element-at transfers u1))
          (t2 (element-at transfers u2))
          (t3 (element-at transfers u3))
          (t4 (element-at transfers u4))
          (t5 (element-at transfers u5))
          (t6 (element-at transfers u6))
          (t7 (element-at transfers u7))
          (t8 (element-at transfers u8))
          (t9 (element-at transfers u9)))
      (asserts! (> total-requested u0) err-invalid-amount)
      (asserts! (>= sender-balance total-requested) err-insufficient-balance)
      (if (is-some t0)
          (let ((e0 (unwrap-panic t0))
                (a0 (get amount e0)))
            (if (> a0 u0)
                (try! (ft-transfer? crypto-etf-token a0 tx-sender (get to e0)))
                true))
          true)
      (if (is-some t1)
          (let ((e1 (unwrap-panic t1))
                (a1 (get amount e1)))
            (if (> a1 u0)
                (try! (ft-transfer? crypto-etf-token a1 tx-sender (get to e1)))
                true))
          true)
      (if (is-some t2)
          (let ((e2 (unwrap-panic t2))
                (a2 (get amount e2)))
            (if (> a2 u0)
                (try! (ft-transfer? crypto-etf-token a2 tx-sender (get to e2)))
                true))
          true)
      (if (is-some t3)
          (let ((e3 (unwrap-panic t3))
                (a3 (get amount e3)))
            (if (> a3 u0)
                (try! (ft-transfer? crypto-etf-token a3 tx-sender (get to e3)))
                true))
          true)
      (if (is-some t4)
          (let ((e4 (unwrap-panic t4))
                (a4 (get amount e4)))
            (if (> a4 u0)
                (try! (ft-transfer? crypto-etf-token a4 tx-sender (get to e4)))
                true))
          true)
      (if (is-some t5)
          (let ((e5 (unwrap-panic t5))
                (a5 (get amount e5)))
            (if (> a5 u0)
                (try! (ft-transfer? crypto-etf-token a5 tx-sender (get to e5)))
                true))
          true)
      (if (is-some t6)
          (let ((e6 (unwrap-panic t6))
                (a6 (get amount e6)))
            (if (> a6 u0)
                (try! (ft-transfer? crypto-etf-token a6 tx-sender (get to e6)))
                true))
          true)
      (if (is-some t7)
          (let ((e7 (unwrap-panic t7))
                (a7 (get amount e7)))
            (if (> a7 u0)
                (try! (ft-transfer? crypto-etf-token a7 tx-sender (get to e7)))
                true))
          true)
      (if (is-some t8)
          (let ((e8 (unwrap-panic t8))
                (a8 (get amount e8)))
            (if (> a8 u0)
                (try! (ft-transfer? crypto-etf-token a8 tx-sender (get to e8)))
                true))
          true)
      (if (is-some t9)
          (let ((e9 (unwrap-panic t9))
                (a9 (get amount e9)))
            (if (> a9 u0)
                (try! (ft-transfer? crypto-etf-token a9 tx-sender (get to e9)))
                true))
          true)
      (ok total-requested))))
(define-public (set-management-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee u1000) err-invalid-amount)
    (var-set management-fee new-fee)
    (ok true)))

(define-public (set-min-mint-amount (new-amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> new-amount u0) err-invalid-amount)
    (var-set min-mint-amount new-amount)
    (ok true)))

(define-public (set-contract-active (active bool))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set contract-active active)
    (ok true)))

(define-public (collect-fees)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (let ((fee-amount (/ (* (ft-get-supply crypto-etf-token) (var-get management-fee)) u10000)))
      (if (> fee-amount u0)
          (begin
            (try! (ft-mint? crypto-etf-token fee-amount contract-owner))
            (ok fee-amount))
          (ok u0)))))

(define-read-only (get-basket-composition)
  (list 
    (map-get? basket-tokens { token-id: u0 })
    (map-get? basket-tokens { token-id: u1 })
    (map-get? basket-tokens { token-id: u2 })
    (map-get? basket-tokens { token-id: u3 })
    (map-get? basket-tokens { token-id: u4 })
    (map-get? basket-tokens { token-id: u5 })
    (map-get? basket-tokens { token-id: u6 })
    (map-get? basket-tokens { token-id: u7 })
    (map-get? basket-tokens { token-id: u8 })
    (map-get? basket-tokens { token-id: u9 })))

(define-read-only (get-user-portfolio (user principal))
  (list
    (get-user-deposit user u0)
    (get-user-deposit user u1)
    (get-user-deposit user u2)
    (get-user-deposit user u3)
    (get-user-deposit user u4)
    (get-user-deposit user u5)
    (get-user-deposit user u6)
    (get-user-deposit user u7)
    (get-user-deposit user u8)
    (get-user-deposit user u9)))

(define-public (emergency-pause)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set contract-active false)
    (ok true)))

(define-public (emergency-unpause)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set contract-active true)
    (ok true)))

(define-read-only (get-contract-info)
  {
    basket-count: (var-get basket-count),
    total-weight: (var-get total-weight),
    management-fee: (var-get management-fee),
    min-mint-amount: (var-get min-mint-amount),
    contract-active: (var-get contract-active),
    total-supply: (ft-get-supply crypto-etf-token)
  })

(define-read-only (calculate-total-basket-value)
  (+ 
    (if (validate-token-at-index u0) (get-user-deposit contract-owner u0) u0)
    (if (validate-token-at-index u1) (get-user-deposit contract-owner u1) u0)
    (if (validate-token-at-index u2) (get-user-deposit contract-owner u2) u0)
    (if (validate-token-at-index u3) (get-user-deposit contract-owner u3) u0)
    (if (validate-token-at-index u4) (get-user-deposit contract-owner u4) u0)
    (if (validate-token-at-index u5) (get-user-deposit contract-owner u5) u0)
    (if (validate-token-at-index u6) (get-user-deposit contract-owner u6) u0)
    (if (validate-token-at-index u7) (get-user-deposit contract-owner u7) u0)
    (if (validate-token-at-index u8) (get-user-deposit contract-owner u8) u0)
    (if (validate-token-at-index u9) (get-user-deposit contract-owner u9) u0)))

(define-public (create-yield-pool (initial-yield uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> initial-yield u0) err-invalid-yield-amount)
    (let ((pool-id (var-get yield-pool-count))
          (total-supply (ft-get-supply crypto-etf-token)))
      (map-set yield-pools
        { pool-id: pool-id }
        {
          total-yield: initial-yield,
          yield-per-token: (if (> total-supply u0) (/ initial-yield total-supply) u0),
          last-update-block: stacks-block-height,
          active: true
        })
      (var-set yield-pool-count (+ pool-id u1))
      (var-set total-distributed-yield (+ (var-get total-distributed-yield) initial-yield))
      (ok pool-id))))

(define-public (distribute-yield (pool-id uint) (yield-amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> yield-amount u0) err-invalid-yield-amount)
    (let ((pool-info (unwrap! (map-get? yield-pools { pool-id: pool-id }) err-invalid-token))
          (total-supply (ft-get-supply crypto-etf-token)))
      (asserts! (get active pool-info) err-invalid-token)
      (asserts! (> total-supply u0) err-invalid-amount)
      (let ((new-yield-per-token (/ yield-amount total-supply))
            (updated-total-yield (+ (get total-yield pool-info) yield-amount)))
        (map-set yield-pools
          { pool-id: pool-id }
          (merge pool-info {
            total-yield: updated-total-yield,
            yield-per-token: (+ (get yield-per-token pool-info) new-yield-per-token),
            last-update-block: stacks-block-height
          }))
        (var-set total-distributed-yield (+ (var-get total-distributed-yield) yield-amount))
        (ok yield-amount)))))

(define-public (claim-yield (pool-id uint))
  (begin
    (let ((pool-info (unwrap! (map-get? yield-pools { pool-id: pool-id }) err-invalid-token))
          (user-balance (ft-get-balance crypto-etf-token tx-sender))
          (user-claim-info (default-to 
            { claimed-amount: u0, last-claim-block: u0, yield-debt: u0 }
            (map-get? user-yield-claims { user: tx-sender, pool-id: pool-id }))))
      (asserts! (get active pool-info) err-invalid-token)
      (asserts! (> user-balance u0) err-insufficient-balance)
      (let ((total-yield-entitled (/ (* user-balance (get yield-per-token pool-info)) u1000000))
            (already-claimed (get claimed-amount user-claim-info))
            (claimable-yield (if (> total-yield-entitled already-claimed) 
                               (- total-yield-entitled already-claimed) 
                               u0)))
        (asserts! (> claimable-yield u0) err-no-yield-available)
        (map-set user-yield-claims
          { user: tx-sender, pool-id: pool-id }
          {
            claimed-amount: (+ already-claimed claimable-yield),
            last-claim-block: stacks-block-height,
            yield-debt: total-yield-entitled
          })
        (ok claimable-yield)))))

(define-read-only (get-yield-pool (pool-id uint))
  (map-get? yield-pools { pool-id: pool-id }))

(define-read-only (get-user-yield-info (user principal) (pool-id uint))
  (map-get? user-yield-claims { user: user, pool-id: pool-id }))

(define-read-only (calculate-claimable-yield (user principal) (pool-id uint))
  (let ((pool-info (map-get? yield-pools { pool-id: pool-id }))
        (user-balance (ft-get-balance crypto-etf-token user))
        (user-claim-info (map-get? user-yield-claims { user: user, pool-id: pool-id })))
    (if (and (is-some pool-info) (get active (unwrap-panic pool-info)))
        (let ((total-yield-entitled (/ (* user-balance (get yield-per-token (unwrap-panic pool-info))) u1000000))
              (already-claimed (if (is-some user-claim-info) 
                                 (get claimed-amount (unwrap-panic user-claim-info)) 
                                 u0)))
          (if (> total-yield-entitled already-claimed) 
              (- total-yield-entitled already-claimed) 
              u0))
        u0)))

(define-read-only (get-yield-pool-count)
  (ok (var-get yield-pool-count)))

(define-read-only (get-total-distributed-yield)
  (ok (var-get total-distributed-yield)))

(define-read-only (get-yield-distribution-rate)
  (ok (var-get yield-distribution-rate)))

(define-public (set-yield-distribution-rate (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-rate u1000) err-invalid-amount)
    (var-set yield-distribution-rate new-rate)
    (ok true)))

(define-public (deactivate-yield-pool (pool-id uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (let ((pool-info (unwrap! (map-get? yield-pools { pool-id: pool-id }) err-invalid-token)))
      (map-set yield-pools
        { pool-id: pool-id }
        (merge pool-info { active: false }))
      (ok true))))

(define-read-only (get-all-yield-pools)
  (list
    (map-get? yield-pools { pool-id: u0 })
    (map-get? yield-pools { pool-id: u1 })
    (map-get? yield-pools { pool-id: u2 })
    (map-get? yield-pools { pool-id: u3 })
    (map-get? yield-pools { pool-id: u4 })))

(define-read-only (get-user-total-claimable-yield (user principal))
  (+
    (calculate-claimable-yield user u0)
    (calculate-claimable-yield user u1)
    (calculate-claimable-yield user u2)
    (calculate-claimable-yield user u3)
    (calculate-claimable-yield user u4)))

(define-public (claim-yield-from-pool (pool-id uint))
  (claim-yield pool-id))

(define-public (create-staking-tier (duration-blocks uint) (reward-multiplier uint) (penalty-rate uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> duration-blocks u0) err-invalid-stake-duration)
    (asserts! (> reward-multiplier u0) err-invalid-amount)
    (asserts! (<= penalty-rate u5000) err-invalid-amount)
    (let ((tier-id (var-get staking-tier-count)))
      (map-set staking-tiers
        { tier-id: tier-id }
        {
          duration-blocks: duration-blocks,
          reward-multiplier: reward-multiplier,
          penalty-rate: penalty-rate,
          active: true
        })
      (var-set staking-tier-count (+ tier-id u1))
      (ok tier-id))))

(define-public (stake-tokens (amount uint) (tier-id uint))
  (begin
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (>= (ft-get-balance crypto-etf-token tx-sender) amount) err-insufficient-balance)
    (let ((tier-info (unwrap! (map-get? staking-tiers { tier-id: tier-id }) err-invalid-stake-duration))
          (stake-id (var-get user-stake-counter)))
      (asserts! (get active tier-info) err-invalid-stake-duration)
      (let ((end-block (+ stacks-block-height (get duration-blocks tier-info))))
        (try! (ft-transfer? crypto-etf-token amount tx-sender (as-contract tx-sender)))
        (map-set user-stakes
          { user: tx-sender, stake-id: stake-id }
          {
            amount: amount,
            tier-id: tier-id,
            start-block: stacks-block-height,
            end-block: end-block,
            claimed-rewards: u0,
            active: true
          })
        (var-set user-stake-counter (+ stake-id u1))
        (var-set total-staked-amount (+ (var-get total-staked-amount) amount))
        (ok stake-id)))))

(define-public (unstake-tokens (stake-id uint))
  (begin
    (let ((stake-info (unwrap! (map-get? user-stakes { user: tx-sender, stake-id: stake-id }) err-stake-not-found)))
      (asserts! (get active stake-info) err-stake-not-found)
      (let ((tier-info (unwrap-panic (map-get? staking-tiers { tier-id: (get tier-id stake-info) })))
            (is-matured (>= stacks-block-height (get end-block stake-info)))
            (stake-amount (get amount stake-info)))
        (let ((final-amount 
                (if is-matured
                    stake-amount
                    (- stake-amount (/ (* stake-amount (get penalty-rate tier-info)) u10000)))))
          (map-set user-stakes
            { user: tx-sender, stake-id: stake-id }
            (merge stake-info { active: false }))
          (var-set total-staked-amount (- (var-get total-staked-amount) stake-amount))
          (try! (as-contract (ft-transfer? crypto-etf-token final-amount tx-sender tx-sender)))
          (ok final-amount))))))

(define-public (claim-staking-rewards (stake-id uint))
  (begin
    (let ((stake-info (unwrap! (map-get? user-stakes { user: tx-sender, stake-id: stake-id }) err-stake-not-found)))
      (asserts! (get active stake-info) err-stake-not-found)
      (let ((tier-info (unwrap-panic (map-get? staking-tiers { tier-id: (get tier-id stake-info) })))
            (blocks-staked (- stacks-block-height (get start-block stake-info)))
            (reward-amount (calculate-staking-reward stake-info tier-info blocks-staked)))
        (asserts! (> reward-amount (get claimed-rewards stake-info)) err-no-yield-available)
        (let ((claimable-reward (- reward-amount (get claimed-rewards stake-info))))
          (map-set user-stakes
            { user: tx-sender, stake-id: stake-id }
            (merge stake-info { claimed-rewards: reward-amount }))
          (try! (ft-mint? crypto-etf-token claimable-reward tx-sender))
          (ok claimable-reward))))))

(define-private (calculate-staking-reward (stake-info (tuple (amount uint) (tier-id uint) (start-block uint) (end-block uint) (claimed-rewards uint) (active bool))) (tier-info (tuple (duration-blocks uint) (reward-multiplier uint) (penalty-rate uint) (active bool))) (blocks-staked uint))
  (let ((base-reward (/ (* (get amount stake-info) (var-get base-staking-reward-rate) blocks-staked) u1000000))
        (multiplied-reward (/ (* base-reward (get reward-multiplier tier-info)) u10000)))
    multiplied-reward))

(define-read-only (get-staking-tier (tier-id uint))
  (map-get? staking-tiers { tier-id: tier-id }))

(define-read-only (get-user-stake (user principal) (stake-id uint))
  (map-get? user-stakes { user: user, stake-id: stake-id }))

(define-read-only (calculate-claimable-staking-reward (user principal) (stake-id uint))
  (let ((stake-info (map-get? user-stakes { user: user, stake-id: stake-id })))
    (if (is-some stake-info)
        (let ((stake-data (unwrap-panic stake-info))
              (tier-info (unwrap-panic (map-get? staking-tiers { tier-id: (get tier-id stake-data) })))
              (blocks-staked (- stacks-block-height (get start-block stake-data))))
          (if (get active stake-data)
              (let ((total-reward (calculate-staking-reward stake-data tier-info blocks-staked)))
                (if (> total-reward (get claimed-rewards stake-data))
                    (- total-reward (get claimed-rewards stake-data))
                    u0))
              u0))
        u0)))

(define-read-only (get-staking-tier-count)
  (ok (var-get staking-tier-count)))

(define-read-only (get-total-staked-amount)
  (ok (var-get total-staked-amount)))

(define-read-only (get-user-stake-counter)
  (ok (var-get user-stake-counter)))

(define-read-only (get-base-staking-reward-rate)
  (ok (var-get base-staking-reward-rate)))

(define-public (set-base-staking-reward-rate (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-rate u1000) err-invalid-amount)
    (var-set base-staking-reward-rate new-rate)
    (ok true)))

(define-public (deactivate-staking-tier (tier-id uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (let ((tier-info (unwrap! (map-get? staking-tiers { tier-id: tier-id }) err-invalid-stake-duration)))
      (map-set staking-tiers
        { tier-id: tier-id }
        (merge tier-info { active: false }))
      (ok true))))

(define-read-only (get-all-staking-tiers)
  (list
    (map-get? staking-tiers { tier-id: u0 })
    (map-get? staking-tiers { tier-id: u1 })
    (map-get? staking-tiers { tier-id: u2 })
    (map-get? staking-tiers { tier-id: u3 })
    (map-get? staking-tiers { tier-id: u4 })))

(define-read-only (get-user-staking-summary (user principal))
  {
    total-stakes: (var-get user-stake-counter),
    stake-0: (map-get? user-stakes { user: user, stake-id: u0 }),
    stake-1: (map-get? user-stakes { user: user, stake-id: u1 }),
    stake-2: (map-get? user-stakes { user: user, stake-id: u2 }),
    stake-3: (map-get? user-stakes { user: user, stake-id: u3 }),
    stake-4: (map-get? user-stakes { user: user, stake-id: u4 })
  })

(define-public (set-target-weight (token-id uint) (target-weight uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (let ((token-info (unwrap! (map-get? basket-tokens { token-id: token-id }) err-invalid-token)))
      (asserts! (get active token-info) err-invalid-token)
      (asserts! (> target-weight u0) err-invalid-ratio)
      (map-set target-weights
        { token-id: token-id }
        {
          target-weight: target-weight,
          current-weight: (get weight token-info),
          last-rebalance-block: stacks-block-height
        })
      (ok true))))

(define-public (update-basket-weight (token-id uint) (new-weight uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (let ((token-info (unwrap! (map-get? basket-tokens { token-id: token-id }) err-invalid-token))
          (old-weight (get weight token-info)))
      (asserts! (get active token-info) err-invalid-token)
      (asserts! (> new-weight u0) err-invalid-ratio)
      (map-set basket-tokens
        { token-id: token-id }
        (merge token-info { weight: new-weight }))
      (var-set total-weight (+ (- (var-get total-weight) old-weight) new-weight))
      (ok true))))

(define-public (execute-rebalance)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (>= (- stacks-block-height (var-get last-rebalance-block)) (var-get min-rebalance-interval)) err-rebalance-in-progress)
    (let ((drift (calculate-portfolio-drift))
          (rebalance-id (var-get rebalance-count))
          (adjust-result (perform-rebalance-adjustments)))
      (asserts! (>= drift (var-get rebalance-threshold)) err-rebalance-not-needed)
      (map-set rebalance-history
        { rebalance-id: rebalance-id }
        {
          block-height: stacks-block-height,
          total-value: (ft-get-supply crypto-etf-token),
          drift-percentage: drift,
          tokens-adjusted: (var-get basket-count),
          executor: tx-sender
        })
      (var-set rebalance-count (+ rebalance-id u1))
      (var-set last-rebalance-block stacks-block-height)
      (ok rebalance-id))))

(define-public (perform-rebalance-adjustments)
  (let ((result-0 (update-weight-for-token u0))
        (result-1 (update-weight-for-token u1))
        (result-2 (update-weight-for-token u2))
        (result-3 (update-weight-for-token u3))
        (result-4 (update-weight-for-token u4))
        (result-5 (update-weight-for-token u5))
        (result-6 (update-weight-for-token u6))
        (result-7 (update-weight-for-token u7))
        (result-8 (update-weight-for-token u8))
        (result-9 (update-weight-for-token u9)))
    (ok true)))

(define-private (update-weight-for-token (token-id uint))
  (let ((target-info (map-get? target-weights { token-id: token-id }))
        (token-info (map-get? basket-tokens { token-id: token-id })))
    (if (and (is-some target-info) (is-some token-info))
        (let ((target-data (unwrap-panic target-info))
              (token-data (unwrap-panic token-info)))
          (if (get active token-data)
              (let ((new-weight (get target-weight target-data))
                    (old-weight (get weight token-data)))
                (if (not (is-eq new-weight old-weight))
                    (begin
                      (map-set basket-tokens
                        { token-id: token-id }
                        (merge token-data { weight: new-weight }))
                      (map-set target-weights
                        { token-id: token-id }
                        (merge target-data { 
                          current-weight: new-weight,
                          last-rebalance-block: stacks-block-height 
                        }))
                      (var-set total-weight (+ (- (var-get total-weight) old-weight) new-weight))
                      true)
                    true))
              true))
        true)))

(define-read-only (calculate-portfolio-drift)
  (+ 
    (calculate-single-token-drift u0)
    (calculate-single-token-drift u1)
    (calculate-single-token-drift u2)
    (calculate-single-token-drift u3)
    (calculate-single-token-drift u4)
    (calculate-single-token-drift u5)
    (calculate-single-token-drift u6)
    (calculate-single-token-drift u7)
    (calculate-single-token-drift u8)
    (calculate-single-token-drift u9)))

(define-private (calculate-single-token-drift (token-id uint))
  (let ((target-info (map-get? target-weights { token-id: token-id }))
        (token-info (map-get? basket-tokens { token-id: token-id })))
    (if (and (is-some target-info) (is-some token-info))
        (let ((target-data (unwrap-panic target-info))
              (token-data (unwrap-panic token-info)))
          (if (get active token-data)
              (let ((target (get target-weight target-data))
                    (current (get weight token-data)))
                (if (> current target)
                    (/ (* (- current target) u10000) target)
                    (if (> target current)
                        (/ (* (- target current) u10000) target)
                        u0)))
              u0))
        u0)))

(define-read-only (check-rebalance-needed)
  (>= (calculate-portfolio-drift) (var-get rebalance-threshold)))

(define-read-only (get-rebalance-history (rebalance-id uint))
  (map-get? rebalance-history { rebalance-id: rebalance-id }))

(define-read-only (get-target-weight (token-id uint))
  (map-get? target-weights { token-id: token-id }))

(define-read-only (get-rebalance-threshold)
  (ok (var-get rebalance-threshold)))

(define-read-only (get-rebalance-count)
  (ok (var-get rebalance-count)))

(define-read-only (get-last-rebalance-block)
  (ok (var-get last-rebalance-block)))

(define-read-only (get-min-rebalance-interval)
  (ok (var-get min-rebalance-interval)))

(define-public (set-rebalance-threshold (new-threshold uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (and (>= new-threshold u100) (<= new-threshold u5000)) err-invalid-rebalance-threshold)
    (var-set rebalance-threshold new-threshold)
    (ok true)))

(define-public (set-min-rebalance-interval (new-interval uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (>= new-interval u144) err-invalid-amount)
    (var-set min-rebalance-interval new-interval)
    (ok true)))

(define-read-only (get-portfolio-status)
  {
    current-drift: (calculate-portfolio-drift),
    rebalance-needed: (check-rebalance-needed),
    threshold: (var-get rebalance-threshold),
    last-rebalance: (var-get last-rebalance-block),
    total-rebalances: (var-get rebalance-count),
    blocks-until-next: (if (>= stacks-block-height (+ (var-get last-rebalance-block) (var-get min-rebalance-interval)))
                          u0
                          (- (+ (var-get last-rebalance-block) (var-get min-rebalance-interval)) stacks-block-height))
  })

(define-read-only (get-all-target-weights)
  (list
    (map-get? target-weights { token-id: u0 })
    (map-get? target-weights { token-id: u1 })
    (map-get? target-weights { token-id: u2 })
    (map-get? target-weights { token-id: u3 })
    (map-get? target-weights { token-id: u4 })
    (map-get? target-weights { token-id: u5 })
    (map-get? target-weights { token-id: u6 })
    (map-get? target-weights { token-id: u7 })
    (map-get? target-weights { token-id: u8 })
    (map-get? target-weights { token-id: u9 })))

(define-read-only (get-recent-rebalance-history)
  (let ((count (var-get rebalance-count)))
    (list
      (if (> count u0) (map-get? rebalance-history { rebalance-id: (- count u1) }) none)
      (if (> count u1) (map-get? rebalance-history { rebalance-id: (- count u2) }) none)
      (if (> count u2) (map-get? rebalance-history { rebalance-id: (- count u3) }) none)
      (if (> count u3) (map-get? rebalance-history { rebalance-id: (- count u4) }) none)
      (if (> count u4) (map-get? rebalance-history { rebalance-id: (- count u5) }) none))))
