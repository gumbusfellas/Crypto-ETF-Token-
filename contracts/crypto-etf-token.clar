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

(define-data-var basket-count uint u0)
(define-data-var total-weight uint u0)
(define-data-var management-fee uint u50)
(define-data-var min-mint-amount uint u1000000)
(define-data-var contract-active bool true)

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
