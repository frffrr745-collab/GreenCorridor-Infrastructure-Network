;; Biodiversity Sightings Ledger Contract
;; Records and verifies species sightings to inform restoration priorities
;; Tracks species diversity and ecological value of corridors

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u300))
(define-constant err-not-found (err u301))
(define-constant err-already-exists (err u302))
(define-constant err-invalid-data (err u303))
(define-constant err-unauthorized (err u304))
(define-constant err-not-verified (err u305))

;; Conservation Status Constants
(define-constant status-common u1)
(define-constant status-uncommon u2)
(define-constant status-rare u3)
(define-constant status-endangered u4)
(define-constant status-critically-endangered u5)

;; Data Variables
(define-data-var sighting-id-nonce uint u0)
(define-data-var species-id-nonce uint u0)
(define-data-var total-sightings uint u0)
(define-data-var verified-sightings uint u0)
(define-data-var total-species uint u0)

;; Data Maps
(define-map species-registry
  { species-id: uint }
  {
    common-name: (string-ascii 100),
    scientific-name: (string-ascii 100),
    category: (string-ascii 50),
    conservation-status: uint,
    native-status: bool,
    ecological-value: uint,
    registered-at: uint,
    registered-by: principal
  }
)

(define-map sightings
  { sighting-id: uint }
  {
    species-id: uint,
    corridor-id: uint,
    observer: principal,
    latitude: int,
    longitude: int,
    observation-date: uint,
    time-of-day: (string-ascii 20),
    weather-conditions: (string-ascii 50),
    specimen-count: uint,
    behavior-notes: (string-ascii 200),
    photo-hash: (optional (buff 32)),
    verified: bool,
    verified-by: (optional principal),
    verification-date: (optional uint)
  }
)

(define-map corridor-biodiversity
  { corridor-id: uint }
  {
    total-species: uint,
    total-sightings: uint,
    diversity-index: uint,
    rare-species-count: uint,
    last-updated: uint
  }
)

(define-map species-occurrence
  { species-id: uint, corridor-id: uint }
  {
    first-sighting: uint,
    last-sighting: uint,
    total-observations: uint,
    peak-season: (string-ascii 20),
    population-trend: (string-ascii 20)
  }
)

(define-map verifiers
  { verifier: principal }
  { authorized: bool, verifications-completed: uint, expertise-areas: (string-ascii 200) }
)

(define-map migration-patterns
  { species-id: uint, year: uint }
  {
    arrival-date: uint,
    departure-date: uint,
    peak-population: uint,
    corridors-used: (list 10 uint)
  }
)

;; Private Functions
(define-private (is-verifier (verifier principal))
  (default-to false (get authorized (map-get? verifiers { verifier: verifier })))
)

(define-private (calculate-diversity-index (species-count uint) (sighting-count uint))
  (if (> sighting-count u0)
    (/ (* species-count u100) sighting-count)
    u0
  )
)

(define-private (update-corridor-stats (corridor-id uint) (species-id uint))
  (let
    (
      (current-stats (default-to 
        { total-species: u0, total-sightings: u0, diversity-index: u0, rare-species-count: u0, last-updated: u0 }
        (map-get? corridor-biodiversity { corridor-id: corridor-id })))
      (new-sightings (+ (get total-sightings current-stats) u1))
    )
    (map-set corridor-biodiversity
      { corridor-id: corridor-id }
      (merge current-stats {
        total-sightings: new-sightings,
        diversity-index: (calculate-diversity-index (get total-species current-stats) new-sightings),
        last-updated: stacks-block-height
      })
    )
    true
  )
)

;; Public Functions

;; Register a new species
(define-public (register-species
    (common-name (string-ascii 100))
    (scientific-name (string-ascii 100))
    (category (string-ascii 50))
    (conservation-status uint)
    (native-status bool)
    (ecological-value uint))
  (let
    (
      (new-id (+ (var-get species-id-nonce) u1))
    )
    (asserts! (is-verifier tx-sender) err-unauthorized)
    (asserts! (and (<= conservation-status u5) (<= ecological-value u100)) err-invalid-data)
    
    (map-set species-registry
      { species-id: new-id }
      {
        common-name: common-name,
        scientific-name: scientific-name,
        category: category,
        conservation-status: conservation-status,
        native-status: native-status,
        ecological-value: ecological-value,
        registered-at: stacks-block-height,
        registered-by: tx-sender
      }
    )
    
    (var-set species-id-nonce new-id)
    (var-set total-species (+ (var-get total-species) u1))
    (ok new-id)
  )
)

;; Record a wildlife sighting
(define-public (record-sighting
    (species-id uint)
    (corridor-id uint)
    (latitude int)
    (longitude int)
    (time-of-day (string-ascii 20))
    (weather-conditions (string-ascii 50))
    (specimen-count uint)
    (behavior-notes (string-ascii 200))
    (photo-hash (optional (buff 32))))
  (let
    (
      (new-id (+ (var-get sighting-id-nonce) u1))
      (species (unwrap! (map-get? species-registry { species-id: species-id }) err-not-found))
    )
    (asserts! (> specimen-count u0) err-invalid-data)
    
    (map-set sightings
      { sighting-id: new-id }
      {
        species-id: species-id,
        corridor-id: corridor-id,
        observer: tx-sender,
        latitude: latitude,
        longitude: longitude,
        observation-date: stacks-block-height,
        time-of-day: time-of-day,
        weather-conditions: weather-conditions,
        specimen-count: specimen-count,
        behavior-notes: behavior-notes,
        photo-hash: photo-hash,
        verified: false,
        verified-by: none,
        verification-date: none
      }
    )
    
    (update-corridor-stats corridor-id species-id)
    (var-set sighting-id-nonce new-id)
    (var-set total-sightings (+ (var-get total-sightings) u1))
    (ok new-id)
  )
)

;; Verify a sighting
(define-public (verify-sighting (sighting-id uint) (approved bool))
  (let
    (
      (sighting (unwrap! (map-get? sightings { sighting-id: sighting-id }) err-not-found))
    )
    (asserts! (is-verifier tx-sender) err-unauthorized)
    (asserts! (not (get verified sighting)) err-already-exists)
    
    (if approved
      (begin
        (map-set sightings
          { sighting-id: sighting-id }
          (merge sighting {
            verified: true,
            verified-by: (some tx-sender),
            verification-date: (some stacks-block-height)
          })
        )
        (var-set verified-sightings (+ (var-get verified-sightings) u1))
        (ok true)
      )
      (ok false)
    )
  )
)

;; Update species occurrence data
(define-public (update-species-occurrence
    (species-id uint)
    (corridor-id uint)
    (peak-season (string-ascii 20))
    (population-trend (string-ascii 20)))
  (let
    (
      (occurrence (default-to
        { first-sighting: stacks-block-height, last-sighting: stacks-block-height, total-observations: u0, peak-season: "", population-trend: "" }
        (map-get? species-occurrence { species-id: species-id, corridor-id: corridor-id })))
    )
    (asserts! (is-verifier tx-sender) err-unauthorized)
    
    (map-set species-occurrence
      { species-id: species-id, corridor-id: corridor-id }
      (merge occurrence {
        last-sighting: stacks-block-height,
        total-observations: (+ (get total-observations occurrence) u1),
        peak-season: peak-season,
        population-trend: population-trend
      })
    )
    (ok true)
  )
)

;; Record migration pattern
(define-public (record-migration-pattern
    (species-id uint)
    (year uint)
    (arrival-date uint)
    (departure-date uint)
    (peak-population uint)
    (corridors-used (list 10 uint)))
  (let
    (
      (species (unwrap! (map-get? species-registry { species-id: species-id }) err-not-found))
    )
    (asserts! (is-verifier tx-sender) err-unauthorized)
    
    (map-set migration-patterns
      { species-id: species-id, year: year }
      {
        arrival-date: arrival-date,
        departure-date: departure-date,
        peak-population: peak-population,
        corridors-used: corridors-used
      }
    )
    (ok true)
  )
)

;; Update corridor biodiversity metrics
(define-public (update-biodiversity-metrics
    (corridor-id uint)
    (species-count uint)
    (rare-species-count uint))
  (let
    (
      (current-stats (default-to 
        { total-species: u0, total-sightings: u0, diversity-index: u0, rare-species-count: u0, last-updated: u0 }
        (map-get? corridor-biodiversity { corridor-id: corridor-id })))
    )
    (asserts! (is-verifier tx-sender) err-unauthorized)
    
    (map-set corridor-biodiversity
      { corridor-id: corridor-id }
      (merge current-stats {
        total-species: species-count,
        rare-species-count: rare-species-count,
        diversity-index: (calculate-diversity-index species-count (get total-sightings current-stats)),
        last-updated: stacks-block-height
      })
    )
    (ok true)
  )
)

;; Authorize verifier
(define-public (authorize-verifier (verifier principal) (expertise-areas (string-ascii 200)))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set verifiers
      { verifier: verifier }
      { authorized: true, verifications-completed: u0, expertise-areas: expertise-areas }
    )
    (ok true)
  )
)

;; Update species conservation status
(define-public (update-conservation-status (species-id uint) (new-status uint))
  (let
    (
      (species (unwrap! (map-get? species-registry { species-id: species-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-status u5) err-invalid-data)
    
    (map-set species-registry
      { species-id: species-id }
      (merge species { conservation-status: new-status })
    )
    (ok true)
  )
)

;; Read-only Functions

(define-read-only (get-species (species-id uint))
  (map-get? species-registry { species-id: species-id })
)

(define-read-only (get-sighting (sighting-id uint))
  (map-get? sightings { sighting-id: sighting-id })
)

(define-read-only (get-corridor-biodiversity (corridor-id uint))
  (map-get? corridor-biodiversity { corridor-id: corridor-id })
)

(define-read-only (get-species-occurrence (species-id uint) (corridor-id uint))
  (map-get? species-occurrence { species-id: species-id, corridor-id: corridor-id })
)

(define-read-only (get-migration-pattern (species-id uint) (year uint))
  (map-get? migration-patterns { species-id: species-id, year: year })
)

(define-read-only (get-total-sightings)
  (var-get total-sightings)
)

(define-read-only (get-verified-sightings)
  (var-get verified-sightings)
)

(define-read-only (get-total-species)
  (var-get total-species)
)

(define-read-only (is-authorized-verifier (verifier principal))
  (is-verifier verifier)
)

(define-read-only (is-sighting-verified (sighting-id uint))
  (match (map-get? sightings { sighting-id: sighting-id })
    sighting (get verified sighting)
    false
  )
)
