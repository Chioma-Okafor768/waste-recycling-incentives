;; Recycling Reward System Contract
;; Tracks recycling activities, manages token rewards, calculates environmental impact, and handles challenges

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-data (err u104))
(define-constant err-insufficient-balance (err u105))

;; Material types
(define-constant material-plastic u1)
(define-constant material-paper u2)
(define-constant material-glass u3)
(define-constant material-metal u4)
(define-constant material-organic u5)

;; Reward rates per kg
(define-constant plastic-rate u10)
(define-constant paper-rate u5)
(define-constant glass-rate u8)
(define-constant metal-rate u15)
(define-constant organic-rate u3)

;; Data Variables
(define-data-var next-user-id uint u1)
(define-data-var next-activity-id uint u1)
(define-data-var next-challenge-id uint u1)
(define-data-var streak-bonus-percentage uint u20)
(define-data-var community-pool uint u0)

;; Data Maps
(define-map users
  principal
  {
    user-id: uint,
    name: (string-ascii 100),
    token-balance: uint,
    total-recycled-kg: uint,
    carbon-offset-kg: uint,
    current-streak: uint,
    longest-streak: uint,
    last-activity: uint,
    registered-at: uint
  }
)

(define-map recycling-activities
  uint
  {
    activity-id: uint,
    user: principal,
    material-type: uint,
    weight-kg: uint,
    verified: bool,
    verifier-device: (string-ascii 100),
    tokens-earned: uint,
    carbon-offset: uint,
    timestamp: uint,
    location: (string-ascii 100)
  }
)

(define-map challenges
  uint
  {
    challenge-id: uint,
    name: (string-ascii 100),
    description: (string-ascii 300),
    target-kg: uint,
    reward-pool: uint,
    start-date: uint,
    end-date: uint,
    participant-count: uint,
    total-recycled: uint,
    active: bool
  }
)

(define-map challenge-participants
  { challenge-id: uint, user: principal }
  {
    joined-at: uint,
    amount-recycled: uint,
    claimed-reward: bool
  }
)

(define-map achievements
  { user: principal, achievement-id: uint }
  {
    name: (string-ascii 100),
    description: (string-ascii 200),
    earned-at: uint
  }
)

(define-map material-stats
  { user: principal, material-type: uint }
  {
    total-kg: uint,
    activity-count: uint,
    tokens-earned: uint
  }
)

(define-map leaderboard
  uint
  {
    user: principal,
    total-kg: uint,
    rank: uint
  }
)

;; Private Functions
(define-private (calculate-reward (material-type uint) (weight-kg uint) (streak uint))
  (let
    (
      (base-rate (if (is-eq material-type material-plastic)
        plastic-rate
        (if (is-eq material-type material-paper)
          paper-rate
          (if (is-eq material-type material-glass)
            glass-rate
            (if (is-eq material-type material-metal)
              metal-rate
              organic-rate
            )
          )
        )
      ))
      (base-reward (* weight-kg base-rate))
      (streak-multiplier (if (> streak u7)
        (+ u100 (var-get streak-bonus-percentage))
        u100
      ))
    )
    (/ (* base-reward streak-multiplier) u100)
  )
)

(define-private (calculate-carbon-offset (material-type uint) (weight-kg uint))
  (let
    (
      (carbon-factor (if (is-eq material-type material-plastic)
        u2500 ;; 2.5 kg CO2 per kg plastic
        (if (is-eq material-type material-paper)
          u900 ;; 0.9 kg CO2 per kg paper
          (if (is-eq material-type material-glass)
            u500 ;; 0.5 kg CO2 per kg glass
            (if (is-eq material-type material-metal)
              u3000 ;; 3 kg CO2 per kg metal
              u200 ;; 0.2 kg CO2 per kg organic
            )
          )
        )
      ))
    )
    (/ (* weight-kg carbon-factor) u1000)
  )
)

(define-private (update-streak (user principal))
  (let
    (
      (user-data (unwrap! (map-get? users user) u0))
      (last-activity (get last-activity user-data))
      (current-streak (get current-streak user-data))
      (days-since (/ (- stacks-block-height last-activity) u144)) ;; ~144 blocks per day
    )
    (if (<= days-since u1)
      (let
        (
          (new-streak (+ current-streak u1))
        )
        (map-set users user
          (merge user-data {
            current-streak: new-streak,
            longest-streak: (if (> new-streak (get longest-streak user-data))
              new-streak
              (get longest-streak user-data)
            ),
            last-activity: stacks-block-height
          }))
        new-streak
      )
      (begin
        (map-set users user
          (merge user-data {
            current-streak: u1,
            last-activity: stacks-block-height
          }))
        u1
      )
    )
  )
)

;; Public Functions - User Management
(define-public (register-user (name (string-ascii 100)))
  (let
    (
      (user-id (var-get next-user-id))
      (caller tx-sender)
    )
    (asserts! (is-none (map-get? users caller)) err-already-exists)
    
    (map-set users caller {
      user-id: user-id,
      name: name,
      token-balance: u0,
      total-recycled-kg: u0,
      carbon-offset-kg: u0,
      current-streak: u0,
      longest-streak: u0,
      last-activity: u0,
      registered-at: stacks-block-height
    })
    
    (var-set next-user-id (+ user-id u1))
    (ok user-id)
  )
)

;; Public Functions - Recycling Activities
(define-public (record-activity (material-type uint) (weight-kg uint) 
                                (verifier-device (string-ascii 100)) (location (string-ascii 100)))
  (let
    (
      (activity-id (var-get next-activity-id))
      (caller tx-sender)
      (user-data (unwrap! (map-get? users caller) err-not-found))
      (streak (update-streak caller))
      (tokens-earned (calculate-reward material-type weight-kg streak))
      (carbon-offset (calculate-carbon-offset material-type weight-kg))
      (material-stat (default-to
        { total-kg: u0, activity-count: u0, tokens-earned: u0 }
        (map-get? material-stats { user: caller, material-type: material-type })
      ))
    )
    (asserts! (> weight-kg u0) err-invalid-data)
    
    (map-set recycling-activities activity-id {
      activity-id: activity-id,
      user: caller,
      material-type: material-type,
      weight-kg: weight-kg,
      verified: false,
      verifier-device: verifier-device,
      tokens-earned: tokens-earned,
      carbon-offset: carbon-offset,
      timestamp: stacks-block-height,
      location: location
    })
    
    (map-set users caller
      (merge user-data {
        token-balance: (+ (get token-balance user-data) tokens-earned),
        total-recycled-kg: (+ (get total-recycled-kg user-data) weight-kg),
        carbon-offset-kg: (+ (get carbon-offset-kg user-data) carbon-offset)
      }))
    
    (map-set material-stats { user: caller, material-type: material-type }
      {
        total-kg: (+ (get total-kg material-stat) weight-kg),
        activity-count: (+ (get activity-count material-stat) u1),
        tokens-earned: (+ (get tokens-earned material-stat) tokens-earned)
      })
    
    (var-set next-activity-id (+ activity-id u1))
    (ok activity-id)
  )
)

(define-public (verify-activity (activity-id uint))
  (let
    (
      (activity (unwrap! (map-get? recycling-activities activity-id) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set recycling-activities activity-id
      (merge activity { verified: true }))
    (ok true)
  )
)

;; Public Functions - Challenges
(define-public (create-challenge (name (string-ascii 100)) (description (string-ascii 300))
                                 (target-kg uint) (reward-pool uint)
                                 (start-date uint) (end-date uint))
  (let
    (
      (challenge-id (var-get next-challenge-id))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> target-kg u0) err-invalid-data)
    (asserts! (> reward-pool u0) err-invalid-data)
    
    (try! (stx-transfer? reward-pool tx-sender (as-contract tx-sender)))
    
    (map-set challenges challenge-id {
      challenge-id: challenge-id,
      name: name,
      description: description,
      target-kg: target-kg,
      reward-pool: reward-pool,
      start-date: start-date,
      end-date: end-date,
      participant-count: u0,
      total-recycled: u0,
      active: true
    })
    
    (var-set next-challenge-id (+ challenge-id u1))
    (ok challenge-id)
  )
)

(define-public (join-challenge (challenge-id uint))
  (let
    (
      (caller tx-sender)
      (challenge (unwrap! (map-get? challenges challenge-id) err-not-found))
    )
    (unwrap! (map-get? users caller) err-not-found)
    (asserts! (get active challenge) err-invalid-data)
    (asserts! (is-none (map-get? challenge-participants { challenge-id: challenge-id, user: caller })) err-already-exists)
    
    (map-set challenge-participants { challenge-id: challenge-id, user: caller } {
      joined-at: stacks-block-height,
      amount-recycled: u0,
      claimed-reward: false
    })
    
    (map-set challenges challenge-id
      (merge challenge { participant-count: (+ (get participant-count challenge) u1) }))
    (ok true)
  )
)

(define-public (update-challenge-progress (challenge-id uint) (amount uint))
  (let
    (
      (caller tx-sender)
      (challenge (unwrap! (map-get? challenges challenge-id) err-not-found))
      (participation (unwrap! (map-get? challenge-participants { challenge-id: challenge-id, user: caller }) err-not-found))
    )
    (map-set challenge-participants { challenge-id: challenge-id, user: caller }
      (merge participation { amount-recycled: (+ (get amount-recycled participation) amount) }))
    
    (map-set challenges challenge-id
      (merge challenge { total-recycled: (+ (get total-recycled challenge) amount) }))
    (ok true)
  )
)

(define-public (claim-challenge-reward (challenge-id uint))
  (let
    (
      (caller tx-sender)
      (challenge (unwrap! (map-get? challenges challenge-id) err-not-found))
      (participation (unwrap! (map-get? challenge-participants { challenge-id: challenge-id, user: caller }) err-not-found))
      (user-data (unwrap! (map-get? users caller) err-not-found))
      (user-share (/ (* (get amount-recycled participation) (get reward-pool challenge)) (get total-recycled challenge)))
    )
    (asserts! (>= stacks-block-height (get end-date challenge)) err-invalid-data)
    (asserts! (not (get claimed-reward participation)) err-already-exists)
    (asserts! (> (get amount-recycled participation) u0) err-invalid-data)
    
    (try! (as-contract (stx-transfer? user-share tx-sender caller)))
    
    (map-set challenge-participants { challenge-id: challenge-id, user: caller }
      (merge participation { claimed-reward: true }))
    (ok user-share)
  )
)

;; Public Functions - Achievements
(define-public (award-achievement (user principal) (achievement-id uint) 
                                 (name (string-ascii 100)) (description (string-ascii 200)))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set achievements { user: user, achievement-id: achievement-id } {
      name: name,
      description: description,
      earned-at: stacks-block-height
    })
    (ok true)
  )
)

;; Public Functions - Token Redemption
(define-public (redeem-tokens (amount uint))
  (let
    (
      (caller tx-sender)
      (user-data (unwrap! (map-get? users caller) err-not-found))
    )
    (asserts! (>= (get token-balance user-data) amount) err-insufficient-balance)
    
    (map-set users caller
      (merge user-data { token-balance: (- (get token-balance user-data) amount) }))
    (ok true)
  )
)

;; Read-only Functions
(define-read-only (get-user (user principal))
  (map-get? users user)
)

(define-read-only (get-activity (activity-id uint))
  (map-get? recycling-activities activity-id)
)

(define-read-only (get-challenge (challenge-id uint))
  (map-get? challenges challenge-id)
)

(define-read-only (get-material-stats (user principal) (material-type uint))
  (map-get? material-stats { user: user, material-type: material-type })
)

(define-read-only (get-challenge-participation (challenge-id uint) (user principal))
  (map-get? challenge-participants { challenge-id: challenge-id, user: user })
)

(define-read-only (get-achievement (user principal) (achievement-id uint))
  (map-get? achievements { user: user, achievement-id: achievement-id })
)

;; title: recycling-reward-system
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

