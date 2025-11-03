;; Contrast Regret Heatmap Contract
;; Visualizes regret intensity by tile size and hubris

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-invalid-input (err u201))
(define-constant err-not-found (err u202))
(define-constant err-already-exists (err u203))
(define-constant err-invalid-range (err u204))

;; Tile size categories
(define-constant tile-small u1)
(define-constant tile-medium u2)
(define-constant tile-large u3)
(define-constant tile-extra-large u4)

;; Hubris level constants
(define-constant hubris-low u1)
(define-constant hubris-medium u2)
(define-constant hubris-high u3)
(define-constant hubris-extreme u4)

;; Contrast level constants
(define-constant contrast-subtle u1)
(define-constant contrast-moderate u2)
(define-constant contrast-bold u3)
(define-constant contrast-dramatic u4)

;; Data Variables
(define-data-var total-assessments uint u0)
(define-data-var total-regret-reports uint u0)

;; Data Maps
(define-map regret-assessments
  { assessment-id: uint }
  {
    tile-size: uint,
    grout-contrast: uint,
    hubris-level: uint,
    predicted-regret: uint,
    confidence-score: uint,
    created-by: principal,
    timestamp: uint
  }
)

(define-map regret-heatmap-data
  { tile-size: uint, contrast-level: uint, hubris-level: uint }
  {
    regret-intensity: uint,
    sample-count: uint,
    avg-time-to-regret: uint,
    peak-regret-period: uint,
    last-updated: uint
  }
)

(define-map user-regret-reports
  { report-id: uint }
  {
    tile-size: uint,
    contrast-level: uint,
    initial-hubris: uint,
    actual-regret: uint,
    time-elapsed: uint,
    regret-description: (string-ascii 200),
    reported-by: principal,
    timestamp: uint
  }
)

(define-map contrast-multipliers
  { tile-size: uint, contrast-level: uint }
  {
    base-multiplier: uint,
    visibility-factor: uint,
    maintenance-burden: uint
  }
)

(define-map user-assessment-count
  { user: principal }
  { count: uint }
)

(define-map tile-specifications
  { spec-id: uint }
  {
    tile-width: uint,
    tile-height: uint,
    grout-width: uint,
    surface-area: uint,
    tile-count: uint,
    size-category: uint
  }
)

;; Private Functions

(define-private (calculate-regret-intensity
    (tile-size uint)
    (contrast uint)
    (hubris uint))
  (let
    (
      (size-factor (* tile-size u15))
      (contrast-factor (* contrast u25))
      (hubris-factor (* hubris u30))
      (raw-intensity (+ (+ size-factor contrast-factor) hubris-factor))
    )
    (if (> raw-intensity u100)
      u100
      raw-intensity
    )
  )
)

(define-private (validate-tile-size (tile-size uint))
  (or
    (is-eq tile-size tile-small)
    (or (is-eq tile-size tile-medium)
      (or (is-eq tile-size tile-large)
        (is-eq tile-size tile-extra-large)))
  )
)

(define-private (validate-hubris-level (hubris uint))
  (or
    (is-eq hubris hubris-low)
    (or (is-eq hubris hubris-medium)
      (or (is-eq hubris hubris-high)
        (is-eq hubris hubris-extreme)))
  )
)

(define-private (validate-contrast-level (contrast uint))
  (or
    (is-eq contrast contrast-subtle)
    (or (is-eq contrast contrast-moderate)
      (or (is-eq contrast contrast-bold)
        (is-eq contrast contrast-dramatic)))
  )
)

(define-private (calculate-confidence
    (tile-size uint)
    (sample-count uint))
  (let
    (
      (size-weight (* tile-size u5))
      (sample-weight (* sample-count u2))
      (confidence (+ size-weight sample-weight))
    )
    (if (> confidence u100)
      u100
      confidence
    )
  )
)

(define-private (estimate-time-to-regret
    (hubris uint)
    (contrast uint))
  (let
    (
      (hubris-delay (* hubris u30))
      (contrast-accelerator (/ u100 contrast))
      (estimated-days (- hubris-delay contrast-accelerator))
    )
    (if (< estimated-days u1)
      u1
      estimated-days
    )
  )
)

;; Public Functions

(define-public (create-regret-assessment
    (tile-size uint)
    (grout-contrast uint)
    (hubris-level uint))
  (let
    (
      (assessment-id (+ (var-get total-assessments) u1))
      (predicted-regret (calculate-regret-intensity tile-size grout-contrast hubris-level))
      (confidence (calculate-confidence tile-size u10))
    )
    (asserts! (validate-tile-size tile-size) err-invalid-input)
    (asserts! (validate-contrast-level grout-contrast) err-invalid-input)
    (asserts! (validate-hubris-level hubris-level) err-invalid-input)
    
    (map-set regret-assessments
      { assessment-id: assessment-id }
      {
        tile-size: tile-size,
        grout-contrast: grout-contrast,
        hubris-level: hubris-level,
        predicted-regret: predicted-regret,
        confidence-score: confidence,
        created-by: tx-sender,
        timestamp: stacks-block-height
      }
    )
    
    (var-set total-assessments assessment-id)
    (ok assessment-id)
  )
)

(define-public (update-heatmap-data
    (tile-size uint)
    (contrast-level uint)
    (hubris-level uint)
    (regret-intensity uint)
    (time-to-regret uint))
  (let
    (
      (existing (default-to
        {
          regret-intensity: u0,
          sample-count: u0,
          avg-time-to-regret: u0,
          peak-regret-period: u0,
          last-updated: u0
        }
        (map-get? regret-heatmap-data
          { tile-size: tile-size, contrast-level: contrast-level, hubris-level: hubris-level })))
      (new-sample-count (+ (get sample-count existing) u1))
      (new-avg-time (/ (+ (* (get avg-time-to-regret existing) (get sample-count existing)) time-to-regret)
                       new-sample-count))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (validate-tile-size tile-size) err-invalid-input)
    (asserts! (validate-contrast-level contrast-level) err-invalid-input)
    (asserts! (validate-hubris-level hubris-level) err-invalid-input)
    
    (ok (map-set regret-heatmap-data
      { tile-size: tile-size, contrast-level: contrast-level, hubris-level: hubris-level }
      {
        regret-intensity: regret-intensity,
        sample-count: new-sample-count,
        avg-time-to-regret: new-avg-time,
        peak-regret-period: time-to-regret,
        last-updated: stacks-block-height
      }
    ))
  )
)

(define-public (submit-regret-report
    (tile-size uint)
    (contrast-level uint)
    (initial-hubris uint)
    (actual-regret uint)
    (time-elapsed uint)
    (description (string-ascii 200)))
  (let
    (
      (report-id (+ (var-get total-regret-reports) u1))
    )
    (asserts! (validate-tile-size tile-size) err-invalid-input)
    (asserts! (validate-contrast-level contrast-level) err-invalid-input)
    (asserts! (validate-hubris-level initial-hubris) err-invalid-input)
    (asserts! (and (>= actual-regret u0) (<= actual-regret u100)) err-invalid-range)
    
    (map-set user-regret-reports
      { report-id: report-id }
      {
        tile-size: tile-size,
        contrast-level: contrast-level,
        initial-hubris: initial-hubris,
        actual-regret: actual-regret,
        time-elapsed: time-elapsed,
        regret-description: description,
        reported-by: tx-sender,
        timestamp: stacks-block-height
      }
    )
    
    (var-set total-regret-reports report-id)
    (ok report-id)
  )
)

(define-public (set-contrast-multiplier
    (tile-size uint)
    (contrast-level uint)
    (base-multiplier uint)
    (visibility-factor uint)
    (maintenance-burden uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (validate-tile-size tile-size) err-invalid-input)
    (asserts! (validate-contrast-level contrast-level) err-invalid-input)
    
    (ok (map-set contrast-multipliers
      { tile-size: tile-size, contrast-level: contrast-level }
      {
        base-multiplier: base-multiplier,
        visibility-factor: visibility-factor,
        maintenance-burden: maintenance-burden
      }
    ))
  )
)

(define-public (record-tile-specification
    (tile-width uint)
    (tile-height uint)
    (grout-width uint)
    (tile-count uint))
  (let
    (
      (spec-id (+ (var-get total-assessments) u1))
      (surface-area (* (* tile-width tile-height) tile-count))
      (size-category (if (<= surface-area u10000)
                       tile-small
                       (if (<= surface-area u50000)
                         tile-medium
                         (if (<= surface-area u100000)
                           tile-large
                           tile-extra-large))))
    )
    (asserts! (> tile-width u0) err-invalid-input)
    (asserts! (> tile-height u0) err-invalid-input)
    (asserts! (> tile-count u0) err-invalid-input)
    
    (ok (map-set tile-specifications
      { spec-id: spec-id }
      {
        tile-width: tile-width,
        tile-height: tile-height,
        grout-width: grout-width,
        surface-area: surface-area,
        tile-count: tile-count,
        size-category: size-category
      }
    ))
  )
)

;; Read-only Functions

(define-read-only (get-regret-assessment (assessment-id uint))
  (map-get? regret-assessments { assessment-id: assessment-id })
)

(define-read-only (get-heatmap-data
    (tile-size uint)
    (contrast-level uint)
    (hubris-level uint))
  (map-get? regret-heatmap-data
    { tile-size: tile-size, contrast-level: contrast-level, hubris-level: hubris-level })
)

(define-read-only (get-regret-report (report-id uint))
  (map-get? user-regret-reports { report-id: report-id })
)

(define-read-only (get-contrast-multiplier (tile-size uint) (contrast-level uint))
  (map-get? contrast-multipliers { tile-size: tile-size, contrast-level: contrast-level })
)

(define-read-only (get-tile-specification (spec-id uint))
  (map-get? tile-specifications { spec-id: spec-id })
)

(define-read-only (get-total-assessments)
  (ok (var-get total-assessments))
)

(define-read-only (get-total-regret-reports)
  (ok (var-get total-regret-reports))
)

(define-read-only (predict-regret-scenario
    (tile-size uint)
    (contrast uint)
    (hubris uint))
  (let
    (
      (intensity (calculate-regret-intensity tile-size contrast hubris))
      (time-estimate (estimate-time-to-regret hubris contrast))
    )
    (ok {
      predicted-intensity: intensity,
      estimated-days-to-regret: time-estimate,
      tile-size: tile-size,
      contrast: contrast,
      hubris: hubris
    })
  )
)

(define-read-only (calculate-visibility-impact (tile-size uint) (contrast uint))
  (let
    (
      (size-impact (* tile-size u20))
      (contrast-impact (* contrast u15))
      (total-impact (+ size-impact contrast-impact))
    )
    (ok { tile-size: tile-size, contrast: contrast, visibility-score: total-impact })
  )
)

;; title: contrast-regret-heatmap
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

