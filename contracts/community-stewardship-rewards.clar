;; Community Stewardship Rewards Contract
;; Distributes rewards to community volunteers for maintenance, planting, and stewardship activities
;; Tracks volunteer contributions and manages merit-based reward distribution

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u400))
(define-constant err-not-found (err u401))
(define-constant err-already-exists (err u402))
(define-constant err-invalid-data (err u403))
(define-constant err-unauthorized (err u404))
(define-constant err-insufficient-balance (err u405))

;; Activity Type Constants
(define-constant activity-maintenance u1)
(define-constant activity-planting u2)
(define-constant activity-monitoring u3)
(define-constant activity-cleanup u4)
(define-constant activity-education u5)

;; Reward Points per Activity Type
(define-constant points-maintenance u10)
(define-constant points-planting u15)
(define-constant points-monitoring u8)
(define-constant points-cleanup u12)
(define-constant points-education u20)

;; Data Variables
(define-data-var activity-id-nonce uint u0)
(define-data-var event-id-nonce uint u0)
(define-data-var total-volunteers uint u0)
(define-data-var total-activities uint u0)
(define-data-var total-rewards-distributed uint u0)
(define-data-var reward-pool-balance uint u0)

;; Data Maps
(define-map volunteers
  { volunteer: principal }
  {
    total-points: uint,
    total-activities: uint,
    total-hours: uint,
    rewards-earned: uint,
    registered-at: uint,
    level: uint,
    active: bool
  }
)

(define-map stewardship-activities
  { activity-id: uint }
  {
    volunteer: principal,
    activity-type: uint,
    corridor-id: uint,
    duration-hours: uint,
    points-awarded: uint,
    description: (string-ascii 200),
    submitted-at: uint,
    verified: bool,
    verified-by: (optional principal),
    verification-date: (optional uint)
  }
)

(define-map planting-events
  { event-id: uint }
  {
    event-name: (string-ascii 100),
    corridor-id: uint,
    organizer: principal,
    event-date: uint,
    trees-planted: uint,
    participants: (list 50 principal),
    total-points-distributed: uint,
    completed: bool
  }
)

(define-map volunteer-levels
  { level: uint }
  {
    level-name: (string-ascii 50),
    min-points: uint,
    max-points: uint,
    bonus-multiplier: uint
  }
)

(define-map activity-verifiers
  { verifier: principal }
  { authorized: bool, activities-verified: uint }
)

(define-map monthly-leaderboard
  { year: uint, month: uint, volunteer: principal }
  {
    points-earned: uint,
    activities-completed: uint,
    rank: uint
  }
)

(define-map reward-claims
  { volunteer: principal, claim-id: uint }
  {
    points-redeemed: uint,
    reward-amount: uint,
    claimed-at: uint,
    status: (string-ascii 20)
  }
)

;; Private Functions
(define-private (is-verifier (verifier principal))
  (default-to false (get authorized (map-get? activity-verifiers { verifier: verifier })))
)

(define-private (calculate-points (activity-type uint) (duration-hours uint))
  (let
    (
      (base-points (if (is-eq activity-type activity-maintenance)
        points-maintenance
        (if (is-eq activity-type activity-planting)
          points-planting
          (if (is-eq activity-type activity-monitoring)
            points-monitoring
            (if (is-eq activity-type activity-cleanup)
              points-cleanup
              (if (is-eq activity-type activity-education)
                points-education
                u0
              )
            )
          )
        )
      ))
    )
    (* base-points duration-hours)
  )
)

(define-private (update-volunteer-level (volunteer principal) (total-points uint))
  (let
    (
      (new-level (if (>= total-points u500)
        u5
        (if (>= total-points u300)
          u4
          (if (>= total-points u150)
            u3
            (if (>= total-points u50)
              u2
              u1
            )
          )
        )
      ))
    )
    new-level
  )
)

;; Public Functions

;; Register as a volunteer
(define-public (register-volunteer)
  (let
    (
      (existing (map-get? volunteers { volunteer: tx-sender }))
    )
    (asserts! (is-none existing) err-already-exists)
    
    (map-set volunteers
      { volunteer: tx-sender }
      {
        total-points: u0,
        total-activities: u0,
        total-hours: u0,
        rewards-earned: u0,
        registered-at: stacks-block-height,
        level: u1,
        active: true
      }
    )
    (var-set total-volunteers (+ (var-get total-volunteers) u1))
    (ok true)
  )
)

;; Submit stewardship activity
(define-public (submit-activity
    (activity-type uint)
    (corridor-id uint)
    (duration-hours uint)
    (description (string-ascii 200)))
  (let
    (
      (new-id (+ (var-get activity-id-nonce) u1))
      (volunteer-data (unwrap! (map-get? volunteers { volunteer: tx-sender }) err-not-found))
      (points (calculate-points activity-type duration-hours))
    )
    (asserts! (and (>= activity-type u1) (<= activity-type u5)) err-invalid-data)
    (asserts! (> duration-hours u0) err-invalid-data)
    
    (map-set stewardship-activities
      { activity-id: new-id }
      {
        volunteer: tx-sender,
        activity-type: activity-type,
        corridor-id: corridor-id,
        duration-hours: duration-hours,
        points-awarded: points,
        description: description,
        submitted-at: stacks-block-height,
        verified: false,
        verified-by: none,
        verification-date: none
      }
    )
    
    (var-set activity-id-nonce new-id)
    (var-set total-activities (+ (var-get total-activities) u1))
    (ok new-id)
  )
)

;; Verify stewardship activity
(define-public (verify-activity (activity-id uint) (approved bool))
  (let
    (
      (activity (unwrap! (map-get? stewardship-activities { activity-id: activity-id }) err-not-found))
      (volunteer-data (unwrap! (map-get? volunteers { volunteer: (get volunteer activity) }) err-not-found))
    )
    (asserts! (is-verifier tx-sender) err-unauthorized)
    (asserts! (not (get verified activity)) err-already-exists)
    
    (if approved
      (let
        (
          (new-points (+ (get total-points volunteer-data) (get points-awarded activity)))
          (new-hours (+ (get total-hours volunteer-data) (get duration-hours activity)))
          (new-activities (+ (get total-activities volunteer-data) u1))
          (new-level (update-volunteer-level (get volunteer activity) new-points))
        )
        (map-set stewardship-activities
          { activity-id: activity-id }
          (merge activity {
            verified: true,
            verified-by: (some tx-sender),
            verification-date: (some stacks-block-height)
          })
        )
        (map-set volunteers
          { volunteer: (get volunteer activity) }
          (merge volunteer-data {
            total-points: new-points,
            total-activities: new-activities,
            total-hours: new-hours,
            level: new-level
          })
        )
        (ok true)
      )
      (ok false)
    )
  )
)

;; Create planting event
(define-public (create-planting-event
    (event-name (string-ascii 100))
    (corridor-id uint)
    (event-date uint)
    (trees-planted uint))
  (let
    (
      (new-id (+ (var-get event-id-nonce) u1))
    )
    (asserts! (is-verifier tx-sender) err-unauthorized)
    (asserts! (> trees-planted u0) err-invalid-data)
    
    (map-set planting-events
      { event-id: new-id }
      {
        event-name: event-name,
        corridor-id: corridor-id,
        organizer: tx-sender,
        event-date: event-date,
        trees-planted: trees-planted,
        participants: (list),
        total-points-distributed: u0,
        completed: false
      }
    )
    
    (var-set event-id-nonce new-id)
    (ok new-id)
  )
)

;; Record event participation
(define-public (record-event-participation (event-id uint) (participants (list 50 principal)))
  (let
    (
      (event (unwrap! (map-get? planting-events { event-id: event-id }) err-not-found))
    )
    (asserts! (is-verifier tx-sender) err-unauthorized)
    (asserts! (not (get completed event)) err-already-exists)
    
    (map-set planting-events
      { event-id: event-id }
      (merge event {
        participants: participants,
        completed: true
      })
    )
    (ok true)
  )
)

;; Update monthly leaderboard
(define-public (update-leaderboard
    (year uint)
    (month uint)
    (points-earned uint)
    (activities-completed uint)
    (rank uint))
  (begin
    (asserts! (is-some (map-get? volunteers { volunteer: tx-sender })) err-not-found)
    
    (map-set monthly-leaderboard
      { year: year, month: month, volunteer: tx-sender }
      {
        points-earned: points-earned,
        activities-completed: activities-completed,
        rank: rank
      }
    )
    (ok true)
  )
)

;; Claim reward
(define-public (claim-reward (claim-id uint) (points-to-redeem uint))
  (let
    (
      (volunteer-data (unwrap! (map-get? volunteers { volunteer: tx-sender }) err-not-found))
      (reward-amount (* points-to-redeem u1000))
    )
    (asserts! (>= (get total-points volunteer-data) points-to-redeem) err-insufficient-balance)
    (asserts! (>= (var-get reward-pool-balance) reward-amount) err-insufficient-balance)
    
    (map-set reward-claims
      { volunteer: tx-sender, claim-id: claim-id }
      {
        points-redeemed: points-to-redeem,
        reward-amount: reward-amount,
        claimed-at: stacks-block-height,
        status: "pending"
      }
    )
    
    (map-set volunteers
      { volunteer: tx-sender }
      (merge volunteer-data {
        total-points: (- (get total-points volunteer-data) points-to-redeem),
        rewards-earned: (+ (get rewards-earned volunteer-data) reward-amount)
      })
    )
    
    (var-set reward-pool-balance (- (var-get reward-pool-balance) reward-amount))
    (var-set total-rewards-distributed (+ (var-get total-rewards-distributed) reward-amount))
    (ok true)
  )
)

;; Authorize activity verifier
(define-public (authorize-verifier (verifier principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set activity-verifiers
      { verifier: verifier }
      { authorized: true, activities-verified: u0 }
    )
    (ok true)
  )
)

;; Fund reward pool
(define-public (fund-reward-pool (amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set reward-pool-balance (+ (var-get reward-pool-balance) amount))
    (ok true)
  )
)

;; Deactivate volunteer
(define-public (deactivate-volunteer (volunteer principal))
  (let
    (
      (volunteer-data (unwrap! (map-get? volunteers { volunteer: volunteer }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set volunteers
      { volunteer: volunteer }
      (merge volunteer-data { active: false })
    )
    (ok true)
  )
)

;; Read-only Functions

(define-read-only (get-volunteer (volunteer principal))
  (map-get? volunteers { volunteer: volunteer })
)

(define-read-only (get-activity (activity-id uint))
  (map-get? stewardship-activities { activity-id: activity-id })
)

(define-read-only (get-event (event-id uint))
  (map-get? planting-events { event-id: event-id })
)

(define-read-only (get-leaderboard-entry (year uint) (month uint) (volunteer principal))
  (map-get? monthly-leaderboard { year: year, month: month, volunteer: volunteer })
)

(define-read-only (get-reward-claim (volunteer principal) (claim-id uint))
  (map-get? reward-claims { volunteer: volunteer, claim-id: claim-id })
)

(define-read-only (get-total-volunteers)
  (var-get total-volunteers)
)

(define-read-only (get-total-activities)
  (var-get total-activities)
)

(define-read-only (get-total-rewards-distributed)
  (var-get total-rewards-distributed)
)

(define-read-only (get-reward-pool-balance)
  (var-get reward-pool-balance)
)

(define-read-only (is-authorized-verifier (verifier principal))
  (is-verifier verifier)
)

(define-read-only (is-activity-verified (activity-id uint))
  (match (map-get? stewardship-activities { activity-id: activity-id })
    activity (get verified activity)
    false
  )
)
