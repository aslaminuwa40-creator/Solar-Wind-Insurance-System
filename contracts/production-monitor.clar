;; Production Monitor Contract
;; Smart meter integration for real-time energy production tracking

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u200))
(define-constant ERR_INVALID_DATA (err u201))
(define-constant ERR_FACILITY_NOT_FOUND (err u202))
(define-constant ERR_ALREADY_EXISTS (err u203))
(define-constant ERR_INSUFFICIENT_DATA (err u204))

;; Minimum data points required for baseline calculation
(define-constant MIN_BASELINE_DATA u30)

;; Maximum allowed deviation from baseline (percentage)
(define-constant MAX_DEVIATION_THRESHOLD u50)

;; Data Maps
(define-map energy-facilities
  { facility-id: (string-ascii 32) }
  {
    owner: principal,
    facility-type: (string-ascii 16), ;; "solar" or "wind" or "hybrid"
    capacity: uint, ;; kW capacity
    location: (string-ascii 64),
    smart-meter-id: (string-ascii 32),
    registered-at: uint,
    active: bool
  }
)

(define-map production-readings
  { facility-id: (string-ascii 32), timestamp: uint }
  {
    energy-output: uint, ;; kWh
    power-output: uint, ;; kW instantaneous
    meter-reading: uint, ;; Cumulative meter reading
    reading-type: (string-ascii 16), ;; "solar", "wind", "total"
    recorded-at-block: uint,
    validator: principal
  }
)

(define-map production-baselines
  { facility-id: (string-ascii 32), period-type: (string-ascii 16) }
  {
    baseline-output: uint, ;; Expected kWh per period
    period-start: uint,
    period-end: uint,
    data-points: uint,
    confidence-score: uint, ;; Percentage
    last-updated: uint
  }
)

(define-map shortfall-events
  { facility-id: (string-ascii 32), event-id: uint }
  {
    actual-output: uint,
    expected-output: uint,
    shortfall-percentage: uint,
    event-timestamp: uint,
    weather-conditions: (string-ascii 64),
    verified: bool,
    recorded-at-block: uint
  }
)

(define-map smart-meter-validators
  { validator: principal }
  {
    authorized: bool,
    facilities-count: uint,
    last-validation: uint
  }
)

;; Data Variables
(define-data-var total-facilities uint u0)
(define-data-var next-event-id uint u1)
(define-data-var authorized-validators (list 20 principal) (list))

;; Private Functions
(define-private (is-facility-owner (facility-id (string-ascii 32)) (user principal))
  (match (map-get? energy-facilities { facility-id: facility-id })
    facility (is-eq (get owner facility) user)
    false
  )
)

(define-private (is-authorized-validator (validator principal))
  (or 
    (is-eq validator CONTRACT_OWNER)
    (match (map-get? smart-meter-validators { validator: validator })
      validator-info (get authorized validator-info)
      false)
  )
)

(define-private (calculate-shortfall-percentage (actual uint) (expected uint))
  (if (>= actual expected)
    u0
    (/ (* (- expected actual) u100) expected)
  )
)

(define-private (is-significant-shortfall (shortfall-percent uint))
  (> shortfall-percent u10) ;; 10% threshold for significant shortfall
)

(define-private (update-baseline-data (facility-id (string-ascii 32)) (period-type (string-ascii 16)) (new-output uint))
  (let (
    (current-baseline (default-to 
      { baseline-output: u0, period-start: u0, period-end: u0, data-points: u0, confidence-score: u0, last-updated: u0 }
      (map-get? production-baselines { facility-id: facility-id, period-type: period-type })))
    (current-points (get data-points current-baseline))
    (current-total (* (get baseline-output current-baseline) current-points))
    (new-total (+ current-total new-output))
    (new-points (+ current-points u1))
    (new-baseline (/ new-total new-points))
    (confidence (if (<= (* new-points u3) u100) (* new-points u3) u100)) ;; Confidence increases with data points
  )
    (map-set production-baselines
      { facility-id: facility-id, period-type: period-type }
      {
        baseline-output: new-baseline,
        period-start: (get period-start current-baseline),
        period-end: stacks-block-height,
        data-points: new-points,
        confidence-score: confidence,
        last-updated: stacks-block-height
      }
    )
    (ok new-baseline)
  )
)

;; Public Functions
(define-public (register-energy-facility 
  (facility-id (string-ascii 32)) 
  (facility-type (string-ascii 16)) 
  (capacity uint) 
  (location (string-ascii 64))
  (smart-meter-id (string-ascii 32)))
  (begin
    (asserts! (is-none (map-get? energy-facilities { facility-id: facility-id })) ERR_ALREADY_EXISTS)
    (asserts! (or (is-eq facility-type "solar") (is-eq facility-type "wind") (is-eq facility-type "hybrid")) ERR_INVALID_DATA)
    (asserts! (> capacity u0) ERR_INVALID_DATA)
    
    (map-set energy-facilities
      { facility-id: facility-id }
      {
        owner: tx-sender,
        facility-type: facility-type,
        capacity: capacity,
        location: location,
        smart-meter-id: smart-meter-id,
        registered-at: stacks-block-height,
        active: true
      }
    )
    
    (var-set total-facilities (+ (var-get total-facilities) u1))
    (ok true)
  )
)

(define-public (submit-production-reading 
  (facility-id (string-ascii 32)) 
  (timestamp uint) 
  (energy-output uint) 
  (power-output uint)
  (meter-reading uint)
  (reading-type (string-ascii 16)))
  (begin
    (asserts! (is-authorized-validator tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-some (map-get? energy-facilities { facility-id: facility-id })) ERR_FACILITY_NOT_FOUND)
    (asserts! (or (is-eq reading-type "solar") (is-eq reading-type "wind") (is-eq reading-type "total")) ERR_INVALID_DATA)
    
    (map-set production-readings
      { facility-id: facility-id, timestamp: timestamp }
      {
        energy-output: energy-output,
        power-output: power-output,
        meter-reading: meter-reading,
        reading-type: reading-type,
        recorded-at-block: stacks-block-height,
        validator: tx-sender
      }
    )
    
    ;; Update baseline data
    (let ((baseline-result (update-baseline-data facility-id "daily" energy-output)))
      (ok true))
  )
)

(define-public (establish-production-baseline 
  (facility-id (string-ascii 32)) 
  (period-type (string-ascii 16))
  (baseline-output uint))
  (begin
    (asserts! (or (is-facility-owner facility-id tx-sender) (is-eq tx-sender CONTRACT_OWNER)) ERR_UNAUTHORIZED)
    (asserts! (is-some (map-get? energy-facilities { facility-id: facility-id })) ERR_FACILITY_NOT_FOUND)
    (asserts! (> baseline-output u0) ERR_INVALID_DATA)
    
    (map-set production-baselines
      { facility-id: facility-id, period-type: period-type }
      {
        baseline-output: baseline-output,
        period-start: stacks-block-height,
        period-end: stacks-block-height,
        data-points: u1,
        confidence-score: u30,
        last-updated: stacks-block-height
      }
    )
    
    (ok true)
  )
)

(define-public (detect-production-shortfall 
  (facility-id (string-ascii 32)) 
  (actual-output uint)
  (expected-output uint)
  (weather-conditions (string-ascii 64)))
  (let (
    (shortfall-percent (calculate-shortfall-percentage actual-output expected-output))
    (event-id (var-get next-event-id))
  )
    (asserts! (is-authorized-validator tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-some (map-get? energy-facilities { facility-id: facility-id })) ERR_FACILITY_NOT_FOUND)
    (asserts! (is-significant-shortfall shortfall-percent) ERR_INSUFFICIENT_DATA)
    
    (map-set shortfall-events
      { facility-id: facility-id, event-id: event-id }
      {
        actual-output: actual-output,
        expected-output: expected-output,
        shortfall-percentage: shortfall-percent,
        event-timestamp: stacks-block-height,
        weather-conditions: weather-conditions,
        verified: false,
        recorded-at-block: stacks-block-height
      }
    )
    
    (var-set next-event-id (+ event-id u1))
    (ok event-id)
  )
)

(define-public (verify-shortfall-event (facility-id (string-ascii 32)) (event-id uint))
  (begin
    (asserts! (or (is-facility-owner facility-id tx-sender) (is-eq tx-sender CONTRACT_OWNER)) ERR_UNAUTHORIZED)
    (asserts! (is-some (map-get? shortfall-events { facility-id: facility-id, event-id: event-id })) ERR_FACILITY_NOT_FOUND)
    
    (map-set shortfall-events
      { facility-id: facility-id, event-id: event-id }
      (merge 
        (unwrap-panic (map-get? shortfall-events { facility-id: facility-id, event-id: event-id }))
        { verified: true }
      )
    )
    
    (ok true)
  )
)

(define-public (authorize-validator (validator principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (< (len (var-get authorized-validators)) u20) ERR_INVALID_DATA)
    
    (map-set smart-meter-validators
      { validator: validator }
      {
        authorized: true,
        facilities-count: u0,
        last-validation: stacks-block-height
      }
    )
    
    (var-set authorized-validators
      (unwrap! (as-max-len?
        (append (var-get authorized-validators) validator) u20)
        ERR_INVALID_DATA))
    (ok true)
  )
)

;; Read-only Functions
(define-read-only (get-energy-facility (facility-id (string-ascii 32)))
  (map-get? energy-facilities { facility-id: facility-id })
)

(define-read-only (get-production-reading (facility-id (string-ascii 32)) (timestamp uint))
  (map-get? production-readings { facility-id: facility-id, timestamp: timestamp })
)

(define-read-only (get-production-baseline (facility-id (string-ascii 32)) (period-type (string-ascii 16)))
  (map-get? production-baselines { facility-id: facility-id, period-type: period-type })
)

(define-read-only (get-shortfall-event (facility-id (string-ascii 32)) (event-id uint))
  (map-get? shortfall-events { facility-id: facility-id, event-id: event-id })
)

(define-read-only (get-validator-info (validator principal))
  (map-get? smart-meter-validators { validator: validator })
)

(define-read-only (get-total-facilities)
  (var-get total-facilities)
)

(define-read-only (get-next-event-id)
  (var-get next-event-id)
)

(define-read-only (calculate-performance-ratio (facility-id (string-ascii 32)) (actual-output uint))
  (match (map-get? production-baselines { facility-id: facility-id, period-type: "daily" })
    baseline
    (let (
      (expected (get baseline-output baseline))
    )
      (if (> expected u0)
        (ok (/ (* actual-output u100) expected))
        ERR_INSUFFICIENT_DATA
      )
    )
    ERR_FACILITY_NOT_FOUND
  )
)

(define-read-only (is-facility-active (facility-id (string-ascii 32)))
  (match (map-get? energy-facilities { facility-id: facility-id })
    facility (get active facility)
    false
  )
)

