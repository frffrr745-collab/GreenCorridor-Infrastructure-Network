;; Canopy Health Monitoring Contract
;; Monitors tree canopy health, heat-island mitigation, and irrigation management
;; Tracks individual tree health and environmental impact metrics

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-already-exists (err u202))
(define-constant err-invalid-data (err u203))
(define-constant err-unauthorized (err u204))

;; Health Status Constants
(define-constant health-excellent u100)
(define-constant health-good u75)
(define-constant health-fair u50)
(define-constant health-poor u25)
(define-constant health-critical u10)

;; Data Variables
(define-data-var tree-id-nonce uint u0)
(define-data-var total-trees uint u0)
(define-data-var total-canopy-area uint u0)
(define-data-var avg-health-score uint u100)
(define-data-var heat-mitigation-index uint u0)

;; Data Maps
(define-map trees
  { tree-id: uint }
  {
    species: (string-ascii 100),
    corridor-id: uint,
    latitude: int,
    longitude: int,
    canopy-diameter: uint,
    height: uint,
    age-years: uint,
    health-status: uint,
    last-assessment: uint,
    planted-at: uint,
    monitored-by: principal,
    active: bool
  }
)

(define-map health-assessments
  { tree-id: uint, assessment-id: uint }
  {
    health-score: uint,
    leaf-density: uint,
    pest-presence: bool,
    disease-detected: bool,
    structural-integrity: uint,
    growth-rate: uint,
    assessed-by: principal,
    assessment-date: uint,
    notes: (string-ascii 200)
  }
)

(define-map irrigation-alerts
  { tree-id: uint, alert-id: uint }
  {
    alert-type: (string-ascii 50),
    severity: uint,
    moisture-level: uint,
    temperature: uint,
    recommended-action: (string-ascii 200),
    created-at: uint,
    resolved: bool
  }
)

(define-map heat-mitigation-data
  { corridor-id: uint, measurement-id: uint }
  {
    ambient-temp: uint,
    surface-temp: uint,
    canopy-coverage: uint,
    temperature-reduction: uint,
    measurement-date: uint,
    measured-by: principal
  }
)

(define-map monitoring-officers
  { officer: principal }
  { authorized: bool, trees-monitored: uint, assessments-completed: uint }
)

(define-map seasonal-data
  { tree-id: uint, season: (string-ascii 20), year: uint }
  {
    canopy-coverage: uint,
    leaf-condition: uint,
    water-consumption: uint,
    growth-measurement: uint
  }
)

;; Private Functions
(define-private (is-monitoring-officer (officer principal))
  (default-to false (get authorized (map-get? monitoring-officers { officer: officer })))
)

(define-private (calculate-health-score (leaf-density uint) (structural-integrity uint) (pest-present bool) (disease-present bool))
  (let
    (
      (base-score (/ (+ leaf-density structural-integrity) u2))
      (pest-penalty (if pest-present u10 u0))
      (disease-penalty (if disease-present u15 u0))
    )
    (if (>= base-score (+ pest-penalty disease-penalty))
      (- base-score (+ pest-penalty disease-penalty))
      u0
    )
  )
)

;; Public Functions

;; Register a new tree for monitoring
(define-public (register-tree
    (species (string-ascii 100))
    (corridor-id uint)
    (latitude int)
    (longitude int)
    (canopy-diameter uint)
    (height uint)
    (age-years uint))
  (let
    (
      (new-id (+ (var-get tree-id-nonce) u1))
    )
    (asserts! (is-monitoring-officer tx-sender) err-unauthorized)
    (asserts! (and (> canopy-diameter u0) (> height u0)) err-invalid-data)
    
    (map-set trees
      { tree-id: new-id }
      {
        species: species,
        corridor-id: corridor-id,
        latitude: latitude,
        longitude: longitude,
        canopy-diameter: canopy-diameter,
        height: height,
        age-years: age-years,
        health-status: health-excellent,
        last-assessment: stacks-block-height,
        planted-at: stacks-block-height,
        monitored-by: tx-sender,
        active: true
      }
    )
    
    (var-set tree-id-nonce new-id)
    (var-set total-trees (+ (var-get total-trees) u1))
    (var-set total-canopy-area (+ (var-get total-canopy-area) (* canopy-diameter canopy-diameter)))
    (ok new-id)
  )
)

;; Submit health assessment
(define-public (submit-health-assessment
    (tree-id uint)
    (assessment-id uint)
    (leaf-density uint)
    (pest-presence bool)
    (disease-detected bool)
    (structural-integrity uint)
    (growth-rate uint)
    (notes (string-ascii 200)))
  (let
    (
      (tree (unwrap! (map-get? trees { tree-id: tree-id }) err-not-found))
      (health-score (calculate-health-score leaf-density structural-integrity pest-presence disease-detected))
    )
    (asserts! (is-monitoring-officer tx-sender) err-unauthorized)
    (asserts! (and (<= leaf-density u100) (<= structural-integrity u100) (<= growth-rate u100)) err-invalid-data)
    (asserts! (is-none (map-get? health-assessments { tree-id: tree-id, assessment-id: assessment-id })) err-already-exists)
    
    (map-set health-assessments
      { tree-id: tree-id, assessment-id: assessment-id }
      {
        health-score: health-score,
        leaf-density: leaf-density,
        pest-presence: pest-presence,
        disease-detected: disease-detected,
        structural-integrity: structural-integrity,
        growth-rate: growth-rate,
        assessed-by: tx-sender,
        assessment-date: stacks-block-height,
        notes: notes
      }
    )
    
    (map-set trees
      { tree-id: tree-id }
      (merge tree {
        health-status: health-score,
        last-assessment: stacks-block-height
      })
    )
    
    (ok true)
  )
)

;; Create irrigation alert
(define-public (create-irrigation-alert
    (tree-id uint)
    (alert-id uint)
    (alert-type (string-ascii 50))
    (severity uint)
    (moisture-level uint)
    (temperature uint)
    (recommended-action (string-ascii 200)))
  (let
    (
      (tree (unwrap! (map-get? trees { tree-id: tree-id }) err-not-found))
    )
    (asserts! (is-monitoring-officer tx-sender) err-unauthorized)
    (asserts! (and (<= severity u100) (<= moisture-level u100)) err-invalid-data)
    (asserts! (is-none (map-get? irrigation-alerts { tree-id: tree-id, alert-id: alert-id })) err-already-exists)
    
    (map-set irrigation-alerts
      { tree-id: tree-id, alert-id: alert-id }
      {
        alert-type: alert-type,
        severity: severity,
        moisture-level: moisture-level,
        temperature: temperature,
        recommended-action: recommended-action,
        created-at: stacks-block-height,
        resolved: false
      }
    )
    (ok true)
  )
)

;; Record heat mitigation measurement
(define-public (record-heat-mitigation
    (corridor-id uint)
    (measurement-id uint)
    (ambient-temp uint)
    (surface-temp uint)
    (canopy-coverage uint)
    (temperature-reduction uint))
  (begin
    (asserts! (is-monitoring-officer tx-sender) err-unauthorized)
    (asserts! (<= canopy-coverage u100) err-invalid-data)
    (asserts! (is-none (map-get? heat-mitigation-data { corridor-id: corridor-id, measurement-id: measurement-id })) err-already-exists)
    
    (map-set heat-mitigation-data
      { corridor-id: corridor-id, measurement-id: measurement-id }
      {
        ambient-temp: ambient-temp,
        surface-temp: surface-temp,
        canopy-coverage: canopy-coverage,
        temperature-reduction: temperature-reduction,
        measurement-date: stacks-block-height,
        measured-by: tx-sender
      }
    )
    (var-set heat-mitigation-index (+ (var-get heat-mitigation-index) temperature-reduction))
    (ok true)
  )
)

;; Record seasonal data
(define-public (record-seasonal-data
    (tree-id uint)
    (season (string-ascii 20))
    (year uint)
    (canopy-coverage uint)
    (leaf-condition uint)
    (water-consumption uint)
    (growth-measurement uint))
  (let
    (
      (tree (unwrap! (map-get? trees { tree-id: tree-id }) err-not-found))
    )
    (asserts! (is-monitoring-officer tx-sender) err-unauthorized)
    (asserts! (and (<= canopy-coverage u100) (<= leaf-condition u100)) err-invalid-data)
    
    (map-set seasonal-data
      { tree-id: tree-id, season: season, year: year }
      {
        canopy-coverage: canopy-coverage,
        leaf-condition: leaf-condition,
        water-consumption: water-consumption,
        growth-measurement: growth-measurement
      }
    )
    (ok true)
  )
)

;; Resolve irrigation alert
(define-public (resolve-alert (tree-id uint) (alert-id uint))
  (let
    (
      (alert (unwrap! (map-get? irrigation-alerts { tree-id: tree-id, alert-id: alert-id }) err-not-found))
    )
    (asserts! (is-monitoring-officer tx-sender) err-unauthorized)
    
    (map-set irrigation-alerts
      { tree-id: tree-id, alert-id: alert-id }
      (merge alert { resolved: true })
    )
    (ok true)
  )
)

;; Authorize monitoring officer
(define-public (authorize-officer (officer principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set monitoring-officers
      { officer: officer }
      { authorized: true, trees-monitored: u0, assessments-completed: u0 }
    )
    (ok true)
  )
)

;; Update tree measurements
(define-public (update-tree-measurements
    (tree-id uint)
    (canopy-diameter uint)
    (height uint))
  (let
    (
      (tree (unwrap! (map-get? trees { tree-id: tree-id }) err-not-found))
    )
    (asserts! (is-monitoring-officer tx-sender) err-unauthorized)
    (asserts! (and (> canopy-diameter u0) (> height u0)) err-invalid-data)
    
    (map-set trees
      { tree-id: tree-id }
      (merge tree {
        canopy-diameter: canopy-diameter,
        height: height
      })
    )
    (ok true)
  )
)

;; Read-only Functions

(define-read-only (get-tree (tree-id uint))
  (map-get? trees { tree-id: tree-id })
)

(define-read-only (get-assessment (tree-id uint) (assessment-id uint))
  (map-get? health-assessments { tree-id: tree-id, assessment-id: assessment-id })
)

(define-read-only (get-alert (tree-id uint) (alert-id uint))
  (map-get? irrigation-alerts { tree-id: tree-id, alert-id: alert-id })
)

(define-read-only (get-heat-mitigation (corridor-id uint) (measurement-id uint))
  (map-get? heat-mitigation-data { corridor-id: corridor-id, measurement-id: measurement-id })
)

(define-read-only (get-seasonal-data (tree-id uint) (season (string-ascii 20)) (year uint))
  (map-get? seasonal-data { tree-id: tree-id, season: season, year: year })
)

(define-read-only (get-total-trees)
  (var-get total-trees)
)

(define-read-only (get-total-canopy-area)
  (var-get total-canopy-area)
)

(define-read-only (get-heat-mitigation-index)
  (var-get heat-mitigation-index)
)

(define-read-only (is-authorized-officer (officer principal))
  (is-monitoring-officer officer)
)
