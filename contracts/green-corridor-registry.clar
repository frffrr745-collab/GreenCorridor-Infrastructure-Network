;; Green Corridor Registry Contract
;; Manages registration, cataloging, and metadata tracking of urban green corridors
;; Tracks vegetation coverage and habitat connectivity metrics

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-data (err u103))
(define-constant err-unauthorized (err u104))

;; Data Variables
(define-data-var corridor-id-nonce uint u0)
(define-data-var total-corridors uint u0)
(define-data-var total-coverage-area uint u0)

;; Data Maps
(define-map corridors
  { corridor-id: uint }
  {
    name: (string-ascii 100),
    location: (string-ascii 200),
    start-latitude: int,
    start-longitude: int,
    end-latitude: int,
    end-longitude: int,
    total-length: uint,
    vegetation-coverage: uint,
    connectivity-index: uint,
    native-species-count: uint,
    registered-at: uint,
    last-updated: uint,
    manager: principal,
    active: bool
  }
)

(define-map corridor-segments
  { corridor-id: uint, segment-id: uint }
  {
    segment-name: (string-ascii 50),
    length: uint,
    width: uint,
    coverage-percentage: uint,
    soil-quality: uint,
    created-at: uint
  }
)

(define-map corridor-connections
  { from-corridor: uint, to-corridor: uint }
  {
    connection-type: (string-ascii 50),
    distance: uint,
    quality-score: uint,
    established-at: uint
  }
)

(define-map managers
  { manager: principal }
  { authorized: bool, corridors-managed: uint }
)

(define-map corridor-history
  { corridor-id: uint, timestamp: uint }
  {
    event-type: (string-ascii 50),
    description: (string-ascii 200),
    recorded-by: principal
  }
)

;; Private Functions
(define-private (is-manager (manager principal))
  (default-to false (get authorized (map-get? managers { manager: manager })))
)

(define-private (validate-coordinates (lat int) (lon int))
  (and (>= lat -90000000) (<= lat 90000000)
       (>= lon -180000000) (<= lon 180000000))
)

;; Public Functions

;; Register a new green corridor
(define-public (register-corridor
    (name (string-ascii 100))
    (location (string-ascii 200))
    (start-lat int)
    (start-lon int)
    (end-lat int)
    (end-lon int)
    (length uint)
    (vegetation-coverage uint)
    (connectivity-index uint)
    (native-species-count uint))
  (let
    (
      (new-id (+ (var-get corridor-id-nonce) u1))
      (caller tx-sender)
    )
    (asserts! (is-manager caller) err-unauthorized)
    (asserts! (and (> length u0) (<= vegetation-coverage u100) (<= connectivity-index u100)) err-invalid-data)
    (asserts! (validate-coordinates start-lat start-lon) err-invalid-data)
    (asserts! (validate-coordinates end-lat end-lon) err-invalid-data)
    
    (map-set corridors
      { corridor-id: new-id }
      {
        name: name,
        location: location,
        start-latitude: start-lat,
        start-longitude: start-lon,
        end-latitude: end-lat,
        end-longitude: end-lon,
        total-length: length,
        vegetation-coverage: vegetation-coverage,
        connectivity-index: connectivity-index,
        native-species-count: native-species-count,
        registered-at: stacks-block-height,
        last-updated: stacks-block-height,
        manager: caller,
        active: true
      }
    )
    
    (var-set corridor-id-nonce new-id)
    (var-set total-corridors (+ (var-get total-corridors) u1))
    (var-set total-coverage-area (+ (var-get total-coverage-area) (* length vegetation-coverage)))
    (ok new-id)
  )
)

;; Update corridor metrics
(define-public (update-corridor-metrics
    (corridor-id uint)
    (vegetation-coverage uint)
    (connectivity-index uint)
    (native-species-count uint))
  (let
    (
      (corridor (unwrap! (map-get? corridors { corridor-id: corridor-id }) err-not-found))
    )
    (asserts! (or (is-eq tx-sender (get manager corridor)) (is-eq tx-sender contract-owner)) err-unauthorized)
    (asserts! (and (<= vegetation-coverage u100) (<= connectivity-index u100)) err-invalid-data)
    
    (map-set corridors
      { corridor-id: corridor-id }
      (merge corridor {
        vegetation-coverage: vegetation-coverage,
        connectivity-index: connectivity-index,
        native-species-count: native-species-count,
        last-updated: stacks-block-height
      })
    )
    (ok true)
  )
)

;; Add segment to corridor
(define-public (add-corridor-segment
    (corridor-id uint)
    (segment-id uint)
    (segment-name (string-ascii 50))
    (length uint)
    (width uint)
    (coverage-percentage uint)
    (soil-quality uint))
  (let
    (
      (corridor (unwrap! (map-get? corridors { corridor-id: corridor-id }) err-not-found))
    )
    (asserts! (or (is-eq tx-sender (get manager corridor)) (is-eq tx-sender contract-owner)) err-unauthorized)
    (asserts! (and (> length u0) (> width u0) (<= coverage-percentage u100) (<= soil-quality u100)) err-invalid-data)
    (asserts! (is-none (map-get? corridor-segments { corridor-id: corridor-id, segment-id: segment-id })) err-already-exists)
    
    (map-set corridor-segments
      { corridor-id: corridor-id, segment-id: segment-id }
      {
        segment-name: segment-name,
        length: length,
        width: width,
        coverage-percentage: coverage-percentage,
        soil-quality: soil-quality,
        created-at: stacks-block-height
      }
    )
    (ok true)
  )
)

;; Establish connection between corridors
(define-public (connect-corridors
    (from-corridor uint)
    (to-corridor uint)
    (connection-type (string-ascii 50))
    (distance uint)
    (quality-score uint))
  (let
    (
      (corridor-from (unwrap! (map-get? corridors { corridor-id: from-corridor }) err-not-found))
      (corridor-to (unwrap! (map-get? corridors { corridor-id: to-corridor }) err-not-found))
    )
    (asserts! (is-manager tx-sender) err-unauthorized)
    (asserts! (<= quality-score u100) err-invalid-data)
    (asserts! (is-none (map-get? corridor-connections { from-corridor: from-corridor, to-corridor: to-corridor })) err-already-exists)
    
    (map-set corridor-connections
      { from-corridor: from-corridor, to-corridor: to-corridor }
      {
        connection-type: connection-type,
        distance: distance,
        quality-score: quality-score,
        established-at: stacks-block-height
      }
    )
    (ok true)
  )
)

;; Record corridor event history
(define-public (record-event
    (corridor-id uint)
    (event-type (string-ascii 50))
    (description (string-ascii 200)))
  (let
    (
      (corridor (unwrap! (map-get? corridors { corridor-id: corridor-id }) err-not-found))
    )
    (asserts! (is-manager tx-sender) err-unauthorized)
    
    (map-set corridor-history
      { corridor-id: corridor-id, timestamp: stacks-block-height }
      {
        event-type: event-type,
        description: description,
        recorded-by: tx-sender
      }
    )
    (ok true)
  )
)

;; Authorize manager
(define-public (authorize-manager (manager principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set managers
      { manager: manager }
      { authorized: true, corridors-managed: u0 }
    )
    (ok true)
  )
)

;; Deactivate corridor
(define-public (deactivate-corridor (corridor-id uint))
  (let
    (
      (corridor (unwrap! (map-get? corridors { corridor-id: corridor-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set corridors
      { corridor-id: corridor-id }
      (merge corridor { active: false, last-updated: stacks-block-height })
    )
    (ok true)
  )
)

;; Read-only Functions

(define-read-only (get-corridor (corridor-id uint))
  (map-get? corridors { corridor-id: corridor-id })
)

(define-read-only (get-segment (corridor-id uint) (segment-id uint))
  (map-get? corridor-segments { corridor-id: corridor-id, segment-id: segment-id })
)

(define-read-only (get-connection (from-corridor uint) (to-corridor uint))
  (map-get? corridor-connections { from-corridor: from-corridor, to-corridor: to-corridor })
)

(define-read-only (get-total-corridors)
  (var-get total-corridors)
)

(define-read-only (get-total-coverage)
  (var-get total-coverage-area)
)

(define-read-only (is-authorized-manager (manager principal))
  (is-manager manager)
)

(define-read-only (get-event (corridor-id uint) (timestamp uint))
  (map-get? corridor-history { corridor-id: corridor-id, timestamp: timestamp })
)
