;; Stain Probability Forecaster Contract
;; Simulates future coffee and spaghetti incidents to predict grout color viability

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-invalid-input (err u101))
(define-constant err-not-found (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-probability (err u104))

;; Stain type constants
(define-constant stain-type-coffee u1)
(define-constant stain-type-spaghetti u2)
(define-constant stain-type-wine u3)
(define-constant stain-type-mud u4)
(define-constant stain-type-grease u5)

;; Grout color constants
(define-constant grout-white u1)
(define-constant grout-gray u2)

;; Data Variables
(define-data-var simulation-count uint u0)
(define-data-var total-incidents-recorded uint u0)

;; Data Maps
(define-map stain-incidents
  { incident-id: uint }
  {
    stain-type: uint,
    grout-color: uint,
    severity: uint,
    timestamp: uint,
    location: (string-ascii 50),
    recorded-by: principal
  }
)

(define-map grout-risk-scores
  { grout-color: uint, stain-type: uint }
  {
    base-probability: uint,
    severity-multiplier: uint,
    incident-count: uint,
    last-updated: uint
  }
)

(define-map simulation-results
  { simulation-id: uint }
  {
    grout-color: uint,
    years-simulated: uint,
    total-incidents: uint,
    avg-severity: uint,
    risk-score: uint,
    confidence-level: uint,
    created-by: principal,
    timestamp: uint
  }
)

(define-map user-simulations
  { user: principal, index: uint }
  { simulation-id: uint }
)

(define-map user-simulation-count
  { user: principal }
  { count: uint }
)

;; Private Functions

(define-private (calculate-risk-score (base-prob uint) (severity uint) (incidents uint))
  (let
    (
      (severity-factor (* severity u10))
      (incident-factor (* incidents u5))
      (raw-score (+ (+ base-prob severity-factor) incident-factor))
    )
    (if (> raw-score u1000)
      u1000
      raw-score
    )
  )
)

(define-private (validate-stain-type (stain-type uint))
  (or
    (is-eq stain-type stain-type-coffee)
    (or (is-eq stain-type stain-type-spaghetti)
      (or (is-eq stain-type stain-type-wine)
        (or (is-eq stain-type stain-type-mud)
          (is-eq stain-type stain-type-grease))))
  )
)

(define-private (validate-grout-color (grout-color uint))
  (or (is-eq grout-color grout-white)
      (is-eq grout-color grout-gray))
)

(define-private (calculate-confidence (years uint) (incidents uint))
  (let
    (
      (year-factor (* years u15))
      (incident-factor (* incidents u3))
      (confidence (+ year-factor incident-factor))
    )
    (if (> confidence u100)
      u100
      confidence
    )
  )
)

;; Public Functions

(define-public (record-stain-incident
    (stain-type uint)
    (grout-color uint)
    (severity uint)
    (location (string-ascii 50)))
  (let
    (
      (incident-id (+ (var-get total-incidents-recorded) u1))
      (current-block stacks-block-height)
    )
    (asserts! (validate-stain-type stain-type) err-invalid-input)
    (asserts! (validate-grout-color grout-color) err-invalid-input)
    (asserts! (and (>= severity u1) (<= severity u10)) err-invalid-input)
    
    (map-set stain-incidents
      { incident-id: incident-id }
      {
        stain-type: stain-type,
        grout-color: grout-color,
        severity: severity,
        timestamp: current-block,
        location: location,
        recorded-by: tx-sender
      }
    )
    
    (var-set total-incidents-recorded incident-id)
    (ok incident-id)
  )
)

(define-public (initialize-risk-score
    (grout-color uint)
    (stain-type uint)
    (base-probability uint)
    (severity-multiplier uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (validate-grout-color grout-color) err-invalid-input)
    (asserts! (validate-stain-type stain-type) err-invalid-input)
    (asserts! (<= base-probability u100) err-invalid-probability)
    
    (ok (map-set grout-risk-scores
      { grout-color: grout-color, stain-type: stain-type }
      {
        base-probability: base-probability,
        severity-multiplier: severity-multiplier,
        incident-count: u0,
        last-updated: stacks-block-height
      }
    ))
  )
)

(define-public (update-risk-score
    (grout-color uint)
    (stain-type uint)
    (new-probability uint))
  (let
    (
      (existing (unwrap! (map-get? grout-risk-scores
        { grout-color: grout-color, stain-type: stain-type })
        err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-probability u100) err-invalid-probability)
    
    (ok (map-set grout-risk-scores
      { grout-color: grout-color, stain-type: stain-type }
      (merge existing { base-probability: new-probability, last-updated: stacks-block-height })
    ))
  )
)

(define-public (run-simulation
    (grout-color uint)
    (years-to-simulate uint)
    (expected-incidents uint)
    (avg-severity uint))
  (let
    (
      (simulation-id (+ (var-get simulation-count) u1))
      (risk-score (calculate-risk-score u50 avg-severity expected-incidents))
      (confidence (calculate-confidence years-to-simulate expected-incidents))
      (user-count (default-to { count: u0 }
        (map-get? user-simulation-count { user: tx-sender })))
      (user-index (get count user-count))
    )
    (asserts! (validate-grout-color grout-color) err-invalid-input)
    (asserts! (and (>= years-to-simulate u1) (<= years-to-simulate u50)) err-invalid-input)
    (asserts! (and (>= avg-severity u1) (<= avg-severity u10)) err-invalid-input)
    
    (map-set simulation-results
      { simulation-id: simulation-id }
      {
        grout-color: grout-color,
        years-simulated: years-to-simulate,
        total-incidents: expected-incidents,
        avg-severity: avg-severity,
        risk-score: risk-score,
        confidence-level: confidence,
        created-by: tx-sender,
        timestamp: stacks-block-height
      }
    )
    
    (map-set user-simulations
      { user: tx-sender, index: user-index }
      { simulation-id: simulation-id }
    )
    
    (map-set user-simulation-count
      { user: tx-sender }
      { count: (+ user-index u1) }
    )
    
    (var-set simulation-count simulation-id)
    (ok simulation-id)
  )
)

;; Read-only Functions

(define-read-only (get-stain-incident (incident-id uint))
  (map-get? stain-incidents { incident-id: incident-id })
)

(define-read-only (get-risk-score (grout-color uint) (stain-type uint))
  (map-get? grout-risk-scores { grout-color: grout-color, stain-type: stain-type })
)

(define-read-only (get-simulation-result (simulation-id uint))
  (map-get? simulation-results { simulation-id: simulation-id })
)

(define-read-only (get-user-simulation (user principal) (index uint))
  (map-get? user-simulations { user: user, index: index })
)

(define-read-only (get-total-simulations)
  (ok (var-get simulation-count))
)

(define-read-only (get-total-incidents)
  (ok (var-get total-incidents-recorded))
)

(define-read-only (get-user-simulation-count (user principal))
  (ok (get count (default-to { count: u0 }
    (map-get? user-simulation-count { user: user }))))
)

(define-read-only (calculate-comparative-risk (grout-color uint) (years uint))
  (let
    (
      (base-incidents (* years u12))
      (risk (calculate-risk-score u50 u5 base-incidents))
    )
    (ok { grout-color: grout-color, estimated-risk: risk, years: years })
  )
)

;; title: stain-probability-forecaster
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

