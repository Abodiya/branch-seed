;; Branch-Seed Notification System
;; A decentralized notification infrastructure for blockchain applications

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-insufficient-stake (err u101))
(define-constant err-seed-not-found (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-invalid-input (err u105))

;; Minimum stake required to plant a seed (in micro-STX)
(define-constant min-stake-amount u1000000)

;; Data Variables
(define-data-var seed-counter uint u0)
(define-data-var total-staked uint u0)

;; Data Maps

;; Notification Seeds planted by developers
(define-map notification-seeds
  { seed-id: uint }
  {
    creator: principal,
    stake-amount: uint,
    trigger-condition: (string-ascii 256),
    branch-logic: (string-ascii 512),
    created-at: uint,
    active: bool
  }
)

;; User notification preferences
(define-map user-preferences
  { user: principal }
  {
    enabled: bool,
    spam-threshold: uint,
    categories: (list 10 (string-ascii 50)),
    last-updated: uint
  }
)

;; User reputation scores
(define-map user-reputation
  { user: principal }
  {
    score: uint,
    engagements: uint,
    spam-reports: uint
  }
)

;; Validator registry
(define-map validators
  { validator: principal }
  {
    stake: uint,
    notifications-validated: uint,
    reputation: uint,
    active: bool
  }
)

;; Seed engagement tracking
(define-map seed-engagement
  { seed-id: uint, user: principal }
  {
    engaged: bool,
    timestamp: uint,
    reward-claimed: bool
  }
)

;; Read-only functions

(define-read-only (get-seed (seed-id uint))
  (map-get? notification-seeds { seed-id: seed-id })
)

(define-read-only (get-user-preferences (user principal))
  (map-get? user-preferences { user: user })
)

(define-read-only (get-user-reputation (user principal))
  (map-get? user-reputation { user: user })
)

(define-read-only (get-validator (validator principal))
  (map-get? validators { validator: validator })
)

(define-read-only (get-seed-counter)
  (var-get seed-counter)
)

(define-read-only (get-total-staked)
  (var-get total-staked)
)

(define-read-only (get-engagement (seed-id uint) (user principal))
  (map-get? seed-engagement { seed-id: seed-id, user: user })
)

;; Public functions

;; Plant a notification seed
(define-public (plant-seed (trigger-condition (string-ascii 256)) (branch-logic (string-ascii 512)) (stake-amount uint))
  (let
    (
      (new-seed-id (+ (var-get seed-counter) u1))
      (current-block block-height)
    )
    ;; Validate stake amount
    (asserts! (>= stake-amount min-stake-amount) err-insufficient-stake)
    
    ;; Validate inputs
    (asserts! (> (len trigger-condition) u0) err-invalid-input)
    (asserts! (> (len branch-logic) u0) err-invalid-input)
    
    ;; Transfer stake from sender
    (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))
    
    ;; Create seed entry
    (map-set notification-seeds
      { seed-id: new-seed-id }
      {
        creator: tx-sender,
        stake-amount: stake-amount,
        trigger-condition: trigger-condition,
        branch-logic: branch-logic,
        created-at: current-block,
        active: true
      }
    )
    
    ;; Update counters
    (var-set seed-counter new-seed-id)
    (var-set total-staked (+ (var-get total-staked) stake-amount))
    
    (ok new-seed-id)
  )
)

;; Set user notification preferences
(define-public (set-preferences (enabled bool) (spam-threshold uint) (categories (list 10 (string-ascii 50))))
  (begin
    (map-set user-preferences
      { user: tx-sender }
      {
        enabled: enabled,
        spam-threshold: spam-threshold,
        categories: categories,
        last-updated: block-height
      }
    )
    (ok true)
  )
)

;; Register as a validator
(define-public (register-validator (stake-amount uint))
  (begin
    ;; Validate stake
    (asserts! (>= stake-amount min-stake-amount) err-insufficient-stake)
    
    ;; Check if already registered
    (asserts! (is-none (map-get? validators { validator: tx-sender })) err-already-exists)
    
    ;; Transfer stake
    (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))
    
    ;; Register validator
    (map-set validators
      { validator: tx-sender }
      {
        stake: stake-amount,
        notifications-validated: u0,
        reputation: u100,
        active: true
      }
    )
    
    (ok true)
  )
)

;; Record user engagement with a notification
(define-public (record-engagement (seed-id uint))
  (let
    (
      (seed-data (unwrap! (map-get? notification-seeds { seed-id: seed-id }) err-seed-not-found))
      (current-engagement (map-get? seed-engagement { seed-id: seed-id, user: tx-sender }))
    )
    ;; Verify seed is active
    (asserts! (get active seed-data) err-seed-not-found)
    
    ;; Record engagement
    (map-set seed-engagement
      { seed-id: seed-id, user: tx-sender }
      {
        engaged: true,
        timestamp: block-height,
        reward-claimed: false
      }
    )
    
    ;; Update user reputation
    (match (map-get? user-reputation { user: tx-sender })
      existing-rep
        (map-set user-reputation
          { user: tx-sender }
          {
            score: (+ (get score existing-rep) u1),
            engagements: (+ (get engagements existing-rep) u1),
            spam-reports: (get spam-reports existing-rep)
          }
        )
      ;; Initialize reputation if not exists
      (map-set user-reputation
        { user: tx-sender }
        {
          score: u1,
          engagements: u1,
          spam-reports: u0
        }
      )
    )
    
    (ok true)
  )
)

;; Deactivate a seed (only creator can do this)
(define-public (deactivate-seed (seed-id uint))
  (let
    (
      (seed-data (unwrap! (map-get? notification-seeds { seed-id: seed-id }) err-seed-not-found))
    )
    ;; Verify caller is creator
    (asserts! (is-eq tx-sender (get creator seed-data)) err-unauthorized)
    
    ;; Deactivate seed
    (map-set notification-seeds
      { seed-id: seed-id }
      (merge seed-data { active: false })
    )
    
    (ok true)
  )
)

;; Report spam (decreases user reputation)
(define-public (report-spam (seed-id uint) (reported-user principal))
  (let
    (
      (seed-data (unwrap! (map-get? notification-seeds { seed-id: seed-id }) err-seed-not-found))
    )
    ;; Update reported user's reputation
    (match (map-get? user-reputation { user: reported-user })
      existing-rep
        (map-set user-reputation
          { user: reported-user }
          {
            score: (if (> (get score existing-rep) u0) (- (get score existing-rep) u1) u0),
            engagements: (get engagements existing-rep),
            spam-reports: (+ (get spam-reports existing-rep) u1)
          }
        )
      ;; Initialize with spam report if not exists
      (map-set user-reputation
        { user: reported-user }
        {
          score: u0,
          engagements: u0,
          spam-reports: u1
        }
      )
    )
    
    (ok true)
  )
)

;; Initialize contract
(begin
  (var-set seed-counter u0)
  (var-set total-staked u0)
)