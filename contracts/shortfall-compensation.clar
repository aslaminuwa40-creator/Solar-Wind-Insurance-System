;; Shortfall Compensation Contract
;; Automated payout system for energy production shortfalls below threshold

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u300))
(define-constant ERR_INVALID_DATA (err u301))
(define-constant ERR_POLICY_NOT_FOUND (err u302))
(define-constant ERR_INSUFFICIENT_FUNDS (err u303))
(define-constant ERR_CLAIM_ALREADY_PROCESSED (err u304))
(define-constant ERR_CLAIM_EXPIRED (err u305))
(define-constant ERR_INVALID_SHORTFALL (err u306))

;; Minimum shortfall percentage to trigger compensation
(define-constant MIN_SHORTFALL_THRESHOLD u15)

;; Maximum compensation per claim as percentage of premium
(define-constant MAX_COMPENSATION_RATIO u500) ;; 500% of premium

;; Claim processing window in blocks (30 days ~ 4320 blocks)
(define-constant CLAIM_WINDOW u4320)

;; Data Maps
(define-map insurance-policies
  { policy-id: (string-ascii 32) }
  {
    facility-id: (string-ascii 32),
    policyholder: principal,
    premium-amount: uint, ;; STX micro-tokens
    coverage-amount: uint, ;; Maximum payout in STX
    deductible-percentage: uint, ;; Percentage deductible
    policy-start: uint,
    policy-end: uint,
    active: bool,
    claims-count: uint
  }
)

(define-map compensation-claims
  { claim-id: uint }
  {
    policy-id: (string-ascii 32),
    facility-id: (string-ascii 32),
    claimant: principal,
    shortfall-percentage: uint,
    actual-output: uint,
    expected-output: uint,
    compensation-amount: uint,
    claim-timestamp: uint,
    processed: bool,
    approved: bool,
    payout-completed: bool,
    weather-verified: bool
  }
)

(define-map policy-fund-balances
  { policy-id: (string-ascii 32) }
  {
    total-premiums: uint,
    total-payouts: uint,
    available-funds: uint,
    last-updated: uint
  }
)

(define-map compensation-formulas
  { formula-type: (string-ascii 16) }
  {
    base-rate: uint, ;; Base compensation rate per % shortfall
    scaling-factor: uint, ;; Multiplier for severe shortfalls
    max-payout-percentage: uint, ;; Max % of coverage amount
    active: bool
  }
)

(define-map authorized-assessors
  { assessor: principal }
  {
    authorized: bool,
    claims-processed: uint,
    accuracy-score: uint,
    last-activity: uint
  }
)

;; Data Variables
(define-data-var next-claim-id uint u1)
(define-data-var total-policies uint u0)
(define-data-var total-claims uint u0)
(define-data-var contract-reserve uint u0)

;; Private Functions
(define-private (is-policy-holder (policy-id (string-ascii 32)) (user principal))
  (match (map-get? insurance-policies { policy-id: policy-id })
    policy (is-eq (get policyholder policy) user)
    false
  )
)

(define-private (is-authorized-assessor (assessor principal))
  (or 
    (is-eq assessor CONTRACT_OWNER)
    (match (map-get? authorized-assessors { assessor: assessor })
      assessor-info (get authorized assessor-info)
      false)
  )
)

(define-private (is-policy-active (policy-id (string-ascii 32)))
  (match (map-get? insurance-policies { policy-id: policy-id })
    policy (and 
      (get active policy)
      (<= (get policy-start policy) stacks-block-height)
      (>= (get policy-end policy) stacks-block-height))
    false
  )
)

(define-private (calculate-compensation-amount 
  (shortfall-percentage uint) 
  (expected-output uint)
  (coverage-amount uint)
  (deductible-percentage uint))
  (let (
    (base-formula (default-to 
      { base-rate: u100, scaling-factor: u150, max-payout-percentage: u80, active: true }
      (map-get? compensation-formulas { formula-type: "standard" })))
    (base-rate (get base-rate base-formula))
    (scaling-factor (if (> shortfall-percentage u50) (get scaling-factor base-formula) u100))
    (adjusted-shortfall (if (> shortfall-percentage deductible-percentage)
      (- shortfall-percentage deductible-percentage)
      u0))
    (raw-compensation (/ (* (* adjusted-shortfall base-rate) expected-output) u10000))
    (scaled-compensation (/ (* raw-compensation scaling-factor) u100))
    (max-allowed (/ (* coverage-amount (get max-payout-percentage base-formula)) u100))
  )
    (if (<= scaled-compensation max-allowed) scaled-compensation max-allowed)
  )
)

(define-private (update-policy-fund-balance (policy-id (string-ascii 32)) (amount uint) (is-payout bool))
  (let (
    (current-balance (default-to 
      { total-premiums: u0, total-payouts: u0, available-funds: u0, last-updated: u0 }
      (map-get? policy-fund-balances { policy-id: policy-id })))
    (new-total-payouts (if is-payout (+ (get total-payouts current-balance) amount) (get total-payouts current-balance)))
    (new-available-funds (if is-payout 
      (- (get available-funds current-balance) amount)
      (+ (get available-funds current-balance) amount)))
  )
    (map-set policy-fund-balances
      { policy-id: policy-id }
      {
        total-premiums: (if (not is-payout) (+ (get total-premiums current-balance) amount) (get total-premiums current-balance)),
        total-payouts: new-total-payouts,
        available-funds: new-available-funds,
        last-updated: stacks-block-height
      }
    )
    (ok true)
  )
)

;; Public Functions
(define-public (create-insurance-policy 
  (policy-id (string-ascii 32))
  (facility-id (string-ascii 32))
  (premium-amount uint)
  (coverage-amount uint)
  (deductible-percentage uint)
  (policy-duration uint))
  (begin
    (asserts! (is-none (map-get? insurance-policies { policy-id: policy-id })) ERR_INVALID_DATA)
    (asserts! (> premium-amount u0) ERR_INVALID_DATA)
    (asserts! (> coverage-amount u0) ERR_INVALID_DATA)
    (asserts! (<= deductible-percentage u50) ERR_INVALID_DATA)
    
    ;; Transfer premium from policyholder to contract
    (try! (stx-transfer? premium-amount tx-sender (as-contract tx-sender)))
    
    (map-set insurance-policies
      { policy-id: policy-id }
      {
        facility-id: facility-id,
        policyholder: tx-sender,
        premium-amount: premium-amount,
        coverage-amount: coverage-amount,
        deductible-percentage: deductible-percentage,
        policy-start: stacks-block-height,
        policy-end: (+ stacks-block-height policy-duration),
        active: true,
        claims-count: u0
      }
    )
    
    ;; Update fund balance
    (let ((balance-result (update-policy-fund-balance policy-id premium-amount false)))
      (var-set total-policies (+ (var-get total-policies) u1))
      (ok true))
  )
)

(define-public (submit-compensation-claim 
  (policy-id (string-ascii 32))
  (facility-id (string-ascii 32))
  (shortfall-percentage uint)
  (actual-output uint)
  (expected-output uint))
  (let (
    (claim-id (var-get next-claim-id))
    (policy (unwrap! (map-get? insurance-policies { policy-id: policy-id }) ERR_POLICY_NOT_FOUND))
    (compensation (calculate-compensation-amount 
      shortfall-percentage 
      expected-output 
      (get coverage-amount policy)
      (get deductible-percentage policy)))
  )
    (asserts! (is-policy-holder policy-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-policy-active policy-id) ERR_POLICY_NOT_FOUND)
    (asserts! (>= shortfall-percentage MIN_SHORTFALL_THRESHOLD) ERR_INVALID_SHORTFALL)
    (asserts! (> expected-output u0) ERR_INVALID_DATA)
    
    (map-set compensation-claims
      { claim-id: claim-id }
      {
        policy-id: policy-id,
        facility-id: facility-id,
        claimant: tx-sender,
        shortfall-percentage: shortfall-percentage,
        actual-output: actual-output,
        expected-output: expected-output,
        compensation-amount: compensation,
        claim-timestamp: stacks-block-height,
        processed: false,
        approved: false,
        payout-completed: false,
        weather-verified: false
      }
    )
    
    (var-set next-claim-id (+ claim-id u1))
    (var-set total-claims (+ (var-get total-claims) u1))
    (ok claim-id)
  )
)

(define-public (process-compensation-claim (claim-id uint) (weather-verified bool) (approve bool))
  (let (
    (claim (unwrap! (map-get? compensation-claims { claim-id: claim-id }) ERR_POLICY_NOT_FOUND))
    (policy-id (get policy-id claim))
    (compensation-amount (get compensation-amount claim))
  )
    (asserts! (is-authorized-assessor tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (get processed claim)) ERR_CLAIM_ALREADY_PROCESSED)
    (asserts! (<= (- stacks-block-height (get claim-timestamp claim)) CLAIM_WINDOW) ERR_CLAIM_EXPIRED)
    
    (map-set compensation-claims
      { claim-id: claim-id }
      (merge claim {
        processed: true,
        approved: approve,
        weather-verified: weather-verified
      })
    )
    
    (ok true)
  )
)

(define-public (execute-compensation-payout (claim-id uint))
  (let (
    (claim (unwrap! (map-get? compensation-claims { claim-id: claim-id }) ERR_POLICY_NOT_FOUND))
    (policy-id (get policy-id claim))
    (compensation-amount (get compensation-amount claim))
    (claimant (get claimant claim))
    (fund-balance (unwrap! (map-get? policy-fund-balances { policy-id: policy-id }) ERR_INSUFFICIENT_FUNDS))
  )
    (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-authorized-assessor tx-sender)) ERR_UNAUTHORIZED)
    (asserts! (get approved claim) ERR_UNAUTHORIZED)
    (asserts! (not (get payout-completed claim)) ERR_CLAIM_ALREADY_PROCESSED)
    (asserts! (>= (get available-funds fund-balance) compensation-amount) ERR_INSUFFICIENT_FUNDS)
    
    ;; Transfer compensation to claimant
    (try! (as-contract (stx-transfer? compensation-amount tx-sender claimant)))
    
    ;; Update claim status
    (map-set compensation-claims
      { claim-id: claim-id }
      (merge claim { payout-completed: true })
    )
    
    ;; Update fund balance and policy claims count
    (let ((balance-result (update-policy-fund-balance policy-id compensation-amount true)))
      (map-set insurance-policies
        { policy-id: policy-id }
        (merge 
          (unwrap-panic (map-get? insurance-policies { policy-id: policy-id }))
          { claims-count: (+ (get claims-count (unwrap-panic (map-get? insurance-policies { policy-id: policy-id }))) u1) }
        )
      )
      (ok true))
  )
)

(define-public (add-policy-funds (policy-id (string-ascii 32)) (amount uint))
  (begin
    (asserts! (or (is-policy-holder policy-id tx-sender) (is-eq tx-sender CONTRACT_OWNER)) ERR_UNAUTHORIZED)
    (asserts! (> amount u0) ERR_INVALID_DATA)
    
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (let ((balance-result (update-policy-fund-balance policy-id amount false)))
      (ok true))
  )
)

(define-public (authorize-assessor (assessor principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    
    (map-set authorized-assessors
      { assessor: assessor }
      {
        authorized: true,
        claims-processed: u0,
        accuracy-score: u100,
        last-activity: stacks-block-height
      }
    )
    (ok true)
  )
)

(define-public (set-compensation-formula 
  (formula-type (string-ascii 16))
  (base-rate uint)
  (scaling-factor uint)
  (max-payout-percentage uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (> base-rate u0) ERR_INVALID_DATA)
    (asserts! (<= max-payout-percentage u100) ERR_INVALID_DATA)
    
    (map-set compensation-formulas
      { formula-type: formula-type }
      {
        base-rate: base-rate,
        scaling-factor: scaling-factor,
        max-payout-percentage: max-payout-percentage,
        active: true
      }
    )
    (ok true)
  )
)


;; Read-only Functions
(define-read-only (get-insurance-policy (policy-id (string-ascii 32)))
  (map-get? insurance-policies { policy-id: policy-id })
)

(define-read-only (get-compensation-claim (claim-id uint))
  (map-get? compensation-claims { claim-id: claim-id })
)

(define-read-only (get-policy-fund-balance (policy-id (string-ascii 32)))
  (map-get? policy-fund-balances { policy-id: policy-id })
)

(define-read-only (get-compensation-formula (formula-type (string-ascii 16)))
  (map-get? compensation-formulas { formula-type: formula-type })
)

(define-read-only (get-assessor-info (assessor principal))
  (map-get? authorized-assessors { assessor: assessor })
)

(define-read-only (get-contract-stats)
  {
    total-policies: (var-get total-policies),
    total-claims: (var-get total-claims),
    next-claim-id: (var-get next-claim-id),
    contract-reserve: (var-get contract-reserve)
  }
)

(define-read-only (calculate-potential-compensation 
  (policy-id (string-ascii 32))
  (shortfall-percentage uint)
  (expected-output uint))
  (match (map-get? insurance-policies { policy-id: policy-id })
    policy
    (ok (calculate-compensation-amount 
      shortfall-percentage 
      expected-output 
      (get coverage-amount policy)
      (get deductible-percentage policy)))
    ERR_POLICY_NOT_FOUND
  )
)

(define-read-only (is-claim-eligible
  (policy-id (string-ascii 32))
  (shortfall-percentage uint))
  (and 
    (is-policy-active policy-id)
    (>= shortfall-percentage MIN_SHORTFALL_THRESHOLD)
  )
)

