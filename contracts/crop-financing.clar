
;; title: crop-financing
;; version: 1.0.0
;; summary: Agricultural commodity financing platform with seasonal crop financing and harvest-based repayment
;; description: Smart contract for managing crop financing loans with weather risk assessment and commodity price hedging

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_LOAN_NOT_FOUND (err u101))
(define-constant ERR_INSUFFICIENT_FUNDS (err u102))
(define-constant ERR_LOAN_ALREADY_EXISTS (err u103))
(define-constant ERR_LOAN_NOT_ACTIVE (err u104))
(define-constant ERR_REPAYMENT_OVERDUE (err u105))
(define-constant ERR_INVALID_AMOUNT (err u106))
(define-constant ERR_WEATHER_RISK_HIGH (err u107))

;; Loan status constants
(define-constant STATUS_PENDING u0)
(define-constant STATUS_ACTIVE u1)
(define-constant STATUS_REPAID u2)
(define-constant STATUS_DEFAULTED u3)
(define-constant STATUS_WEATHER_CLAIMED u4)

;; data vars
(define-data-var loan-counter uint u0)
(define-data-var total-funds uint u0)
(define-data-var weather-insurance-pool uint u0)

;; data maps
(define-map loans
  { loan-id: uint }
  {
    borrower: principal,
    amount: uint,
    interest-rate: uint, ;; basis points (e.g., 500 = 5%)
    crop-type: (string-ascii 32),
    expected-harvest-date: uint, ;; block height
    commodity-price-at-loan: uint, ;; price in micro-STX
    weather-risk-score: uint, ;; 0-100 (higher = riskier)
    status: uint,
    repayment-amount: uint,
    created-at: uint,
    repaid-at: (optional uint)
  }
)

(define-map farmer-profiles
  { farmer: principal }
  {
    credit-score: uint, ;; 0-1000
    total-loans: uint,
    successful-repayments: uint,
    defaulted-loans: uint,
    registered-at: uint
  }
)

(define-map crop-price-feed
  { crop-type: (string-ascii 32) }
  {
    current-price: uint, ;; price in micro-STX per unit
    last-updated: uint,
    volatility-index: uint ;; 0-100
  }
)

(define-map weather-claims
  { loan-id: uint }
  {
    claim-amount: uint,
    weather-event: (string-ascii 64),
    verified: bool,
    processed-at: uint
  }
)

;; public functions

;; Register farmer profile
(define-public (register-farmer)
  (let (
    (farmer tx-sender)
    (existing-profile (map-get? farmer-profiles { farmer: farmer }))
  )
    (if (is-none existing-profile)
      (begin
        (map-set farmer-profiles
          { farmer: farmer }
          {
            credit-score: u600, ;; Starting credit score
            total-loans: u0,
            successful-repayments: u0,
            defaulted-loans: u0,
            registered-at: stacks-block-height
          }
        )
        (ok "Farmer registered successfully")
      )
      (ok "Farmer already registered")
    )
  )
)

;; Apply for crop financing loan
(define-public (apply-for-loan
  (amount uint)
  (crop-type (string-ascii 32))
  (expected-harvest-blocks uint)
  (commodity-price uint)
  (weather-risk-score uint)
)
  (let (
    (borrower tx-sender)
    (loan-id (+ (var-get loan-counter) u1))
    (interest-rate (calculate-interest-rate borrower weather-risk-score))
    (repayment-amount (+ amount (/ (* amount interest-rate) u10000)))
    (expected-harvest-date (+ stacks-block-height expected-harvest-blocks))
  )
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (<= weather-risk-score u100) ERR_WEATHER_RISK_HIGH)
    (asserts! (>= (var-get total-funds) amount) ERR_INSUFFICIENT_FUNDS)
    
    ;; Check if farmer is registered
    (match (map-get? farmer-profiles { farmer: borrower })
      farmer-profile
      (begin
        ;; Create loan record
        (map-set loans
          { loan-id: loan-id }
          {
            borrower: borrower,
            amount: amount,
            interest-rate: interest-rate,
            crop-type: crop-type,
            expected-harvest-date: expected-harvest-date,
            commodity-price-at-loan: commodity-price,
            weather-risk-score: weather-risk-score,
            status: STATUS_ACTIVE,
            repayment-amount: repayment-amount,
            created-at: stacks-block-height,
            repaid-at: none
          }
        )
        
        ;; Update farmer profile
        (map-set farmer-profiles
          { farmer: borrower }
          (merge farmer-profile { total-loans: (+ (get total-loans farmer-profile) u1) })
        )
        
        ;; Update contract state
        (var-set loan-counter loan-id)
        (var-set total-funds (- (var-get total-funds) amount))
        
        ;; Update crop price feed
        (map-set crop-price-feed
          { crop-type: crop-type }
          {
            current-price: commodity-price,
            last-updated: stacks-block-height,
            volatility-index: (min-uint u100 (+ weather-risk-score u10))
          }
        )
        
        (ok loan-id)
      )
      ERR_UNAUTHORIZED ;; Farmer not registered
    )
  )
)

;; Repay loan
(define-public (repay-loan (loan-id uint))
  (let (
    (loan (unwrap! (map-get? loans { loan-id: loan-id }) ERR_LOAN_NOT_FOUND))
    (borrower (get borrower loan))
    (repayment-amount (get repayment-amount loan))
  )
    (asserts! (is-eq tx-sender borrower) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status loan) STATUS_ACTIVE) ERR_LOAN_NOT_ACTIVE)
    
    ;; Process repayment
    (try! (stx-transfer? repayment-amount borrower (as-contract tx-sender)))
    
    ;; Update loan status
    (map-set loans
      { loan-id: loan-id }
      (merge loan {
        status: STATUS_REPAID,
        repaid-at: (some stacks-block-height)
      })
    )
    
    ;; Update farmer credit score
    (match (map-get? farmer-profiles { farmer: borrower })
      farmer-profile
      (map-set farmer-profiles
        { farmer: borrower }
        (merge farmer-profile {
          successful-repayments: (+ (get successful-repayments farmer-profile) u1),
          credit-score: (min-uint u1000 (+ (get credit-score farmer-profile) u20))
        })
      )
      false
    )
    
    ;; Return funds to pool
    (var-set total-funds (+ (var-get total-funds) repayment-amount))
    
    (ok "Loan repaid successfully")
  )
)

;; File weather insurance claim
(define-public (file-weather-claim
  (loan-id uint)
  (weather-event (string-ascii 64))
  (claim-amount uint)
)
  (let (
    (loan (unwrap! (map-get? loans { loan-id: loan-id }) ERR_LOAN_NOT_FOUND))
    (borrower (get borrower loan))
  )
    (asserts! (is-eq tx-sender borrower) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status loan) STATUS_ACTIVE) ERR_LOAN_NOT_ACTIVE)
    (asserts! (<= claim-amount (get amount loan)) ERR_INVALID_AMOUNT)
    
    ;; Record weather claim
    (map-set weather-claims
      { loan-id: loan-id }
      {
        claim-amount: claim-amount,
        weather-event: weather-event,
        verified: false,
        processed-at: stacks-block-height
      }
    )
    
    (ok "Weather claim filed successfully")
  )
)

;; Admin function: Process weather claim
(define-public (process-weather-claim (loan-id uint) (approved bool))
  (let (
    (loan (unwrap! (map-get? loans { loan-id: loan-id }) ERR_LOAN_NOT_FOUND))
    (claim (unwrap! (map-get? weather-claims { loan-id: loan-id }) ERR_LOAN_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    
    (if approved
      (let (
        (claim-amount (get claim-amount claim))
        (insurance-payout (min-uint claim-amount (var-get weather-insurance-pool)))
      )
        ;; Update loan status
        (map-set loans
          { loan-id: loan-id }
          (merge loan { status: STATUS_WEATHER_CLAIMED })
        )
        
        ;; Pay out from insurance pool
        (var-set weather-insurance-pool (- (var-get weather-insurance-pool) insurance-payout))
        
        ;; Update claim as verified
        (map-set weather-claims
          { loan-id: loan-id }
          (merge claim { verified: true })
        )
        
        (ok insurance-payout)
      )
      (begin
        ;; Reject claim
        (map-delete weather-claims { loan-id: loan-id })
        (ok u0)
      )
    )
  )
)

;; Admin function: Add funds to contract
(define-public (add-funds (amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (var-set total-funds (+ (var-get total-funds) amount))
    (ok "Funds added successfully")
  )
)

;; Admin function: Add to weather insurance pool
(define-public (fund-weather-insurance (amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (var-set weather-insurance-pool (+ (var-get weather-insurance-pool) amount))
    (ok "Weather insurance funded successfully")
  )
)

;; read only functions

;; Get loan details
(define-read-only (get-loan (loan-id uint))
  (map-get? loans { loan-id: loan-id })
)

;; Get farmer profile
(define-read-only (get-farmer-profile (farmer principal))
  (map-get? farmer-profiles { farmer: farmer })
)

;; Get crop price
(define-read-only (get-crop-price (crop-type (string-ascii 32)))
  (map-get? crop-price-feed { crop-type: crop-type })
)

;; Get weather claim
(define-read-only (get-weather-claim (loan-id uint))
  (map-get? weather-claims { loan-id: loan-id })
)

;; Get contract stats
(define-read-only (get-contract-stats)
  {
    total-loans: (var-get loan-counter),
    available-funds: (var-get total-funds),
    weather-insurance-pool: (var-get weather-insurance-pool)
  }
)

;; Calculate loan eligibility
(define-read-only (calculate-loan-eligibility (farmer principal) (amount uint) (weather-risk-score uint))
  (match (map-get? farmer-profiles { farmer: farmer })
    farmer-profile
    (let (
      (credit-score (get credit-score farmer-profile))
      (max-loan-amount (/ (* credit-score amount) u1000))
      (risk-adjusted-amount (if (> weather-risk-score u75) (/ amount u2) amount))
    )
      {
        eligible: (and (>= credit-score u400) (<= amount max-loan-amount) (<= weather-risk-score u85)),
        max-amount: (min-uint max-loan-amount risk-adjusted-amount),
        suggested-interest-rate: (calculate-interest-rate farmer weather-risk-score)
      }
    )
    { eligible: false, max-amount: u0, suggested-interest-rate: u0 }
  )
)

;; private functions

;; Helper function for minimum of two uints
(define-private (min-uint (a uint) (b uint))
  (if (<= a b) a b)
)

;; Calculate interest rate based on farmer profile and weather risk
(define-private (calculate-interest-rate (farmer principal) (weather-risk-score uint))
  (match (map-get? farmer-profiles { farmer: farmer })
    farmer-profile
    (let (
      (credit-score (get credit-score farmer-profile))
      (base-rate u500) ;; 5%
      (credit-adjustment (if (>= credit-score u800) u0 (- u800 credit-score)))
      (weather-adjustment (* weather-risk-score u10))
    )
      (+ base-rate credit-adjustment weather-adjustment)
    )
    u1000 ;; Default 10% for unregistered farmers
  )
)
