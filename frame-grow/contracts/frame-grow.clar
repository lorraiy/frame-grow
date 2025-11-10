;; Frame-Grow DAO Governance Platform
;; Implements Dynamic Commitment Scaling and Multi-dimensional Reputation

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-voted (err u103))
(define-constant err-proposal-closed (err u104))
(define-constant err-insufficient-balance (err u105))
(define-constant err-invalid-duration (err u106))
(define-constant err-invalid-amount (err u107))

;; Data Variables
(define-data-var proposal-counter uint u0)
(define-data-var min-lock-duration uint u144) ;; ~1 day in blocks
(define-data-var max-lock-duration uint u52560) ;; ~1 year in blocks
(define-data-var base-voting-power uint u100)

;; Token Lock Structure
(define-map token-locks
  principal
  {
    amount: uint,
    unlock-height: uint,
    lock-start: uint,
    accumulated-score: uint
  }
)

;; Reputation System
(define-map user-reputation
  principal
  {
    total-votes: uint,
    successful-predictions: uint,
    proposals-created: uint,
    discussion-score: uint,
    accuracy-rating: uint
  }
)

;; Proposal Structure
(define-map proposals
  uint
  {
    proposer: principal,
    title: (string-ascii 256),
    description: (string-utf8 1024),
    voting-start: uint,
    voting-end: uint,
    yes-votes: uint,
    no-votes: uint,
    total-voting-power: uint,
    status: (string-ascii 20),
    impact-level: uint,
    required-threshold: uint,
    executed: bool
  }
)

;; Vote Records
(define-map votes
  {proposal-id: uint, voter: principal}
  {
    vote: bool,
    voting-power: uint,
    predicted-outcome: bool,
    block-height: uint
  }
)

;; Proposal Frame Templates
(define-map proposal-frames
  uint
  {
    impact-assessment: (string-utf8 512),
    resource-allocation: (string-utf8 512),
    timeline: (string-utf8 256),
    success-metrics: (string-utf8 512)
  }
)

;; Read-only functions

(define-read-only (get-token-lock (user principal))
  (map-get? token-locks user)
)

(define-read-only (get-user-reputation (user principal))
  (default-to 
    {
      total-votes: u0,
      successful-predictions: u0,
      proposals-created: u0,
      discussion-score: u0,
      accuracy-rating: u0
    }
    (map-get? user-reputation user)
  )
)

(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals proposal-id)
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
  (map-get? votes {proposal-id: proposal-id, voter: voter})
)

(define-read-only (get-proposal-frame (proposal-id uint))
  (map-get? proposal-frames proposal-id)
)

(define-read-only (calculate-voting-power (user principal))
  (let
    (
      (lock-info (unwrap! (get-token-lock user) u0))
      (reputation (get-user-reputation user))
      (lock-duration (- (get unlock-height lock-info) (get lock-start lock-info)))
      (time-multiplier (/ (* lock-duration u100) (var-get max-lock-duration)))
      (reputation-bonus (+ 
        (/ (get successful-predictions reputation) u10)
        (/ (get discussion-score reputation) u20)
      ))
      (base-power (* (get amount lock-info) (var-get base-voting-power)))
    )
    (+ base-power (* base-power (+ time-multiplier reputation-bonus) (/ u1 u100)))
  )
)

(define-read-only (get-proposal-status (proposal-id uint))
  (let
    (
      (proposal-data (unwrap! (get-proposal proposal-id) (err err-not-found)))
      (current-height block-height)
    )
    (ok {
      proposal-id: proposal-id,
      status: (get status proposal-data),
      yes-votes: (get yes-votes proposal-data),
      no-votes: (get no-votes proposal-data),
      is-active: (and 
        (>= current-height (get voting-start proposal-data))
        (<= current-height (get voting-end proposal-data))
      ),
      threshold-met: (>= 
        (get yes-votes proposal-data)
        (* (get total-voting-power proposal-data) (get required-threshold proposal-data) (/ u1 u100))
      )
    })
  )
)

;; Public functions

(define-public (lock-tokens (amount uint) (duration uint))
  (let
    (
      (current-lock (get-token-lock tx-sender))
      (unlock-height (+ block-height duration))
    )
    (asserts! (>= duration (var-get min-lock-duration)) err-invalid-duration)
    (asserts! (<= duration (var-get max-lock-duration)) err-invalid-duration)
    (asserts! (> amount u0) err-invalid-amount)
    
    (match current-lock
      existing-lock
        (begin
          (map-set token-locks tx-sender
            {
              amount: (+ (get amount existing-lock) amount),
              unlock-height: (if (> unlock-height (get unlock-height existing-lock)) 
                unlock-height 
                (get unlock-height existing-lock)
              ),
              lock-start: (get lock-start existing-lock),
              accumulated-score: (+ (get accumulated-score existing-lock) u1)
            }
          )
          (ok true)
        )
      (begin
        (map-set token-locks tx-sender
          {
            amount: amount,
            unlock-height: unlock-height,
            lock-start: block-height,
            accumulated-score: u0
          }
        )
        (ok true)
      )
    )
  )
)

(define-public (unlock-tokens)
  (let
    (
      (lock-info (unwrap! (get-token-lock tx-sender) err-not-found))
    )
    (asserts! (>= block-height (get unlock-height lock-info)) err-unauthorized)
    (map-delete token-locks tx-sender)
    (ok (get amount lock-info))
  )
)

(define-public (create-proposal 
  (title (string-ascii 256))
  (description (string-utf8 1024))
  (voting-duration uint)
  (impact-level uint)
  (impact-assessment (string-utf8 512))
  (resource-allocation (string-utf8 512))
  (timeline (string-utf8 256))
  (success-metrics (string-utf8 512))
)
  (let
    (
      (proposal-id (+ (var-get proposal-counter) u1))
      (voting-start block-height)
      (voting-end (+ block-height voting-duration))
      (required-threshold (+ u50 (* impact-level u5)))
    )
    (asserts! (is-some (get-token-lock tx-sender)) err-unauthorized)
    
    (map-set proposals proposal-id
      {
        proposer: tx-sender,
        title: title,
        description: description,
        voting-start: voting-start,
        voting-end: voting-end,
        yes-votes: u0,
        no-votes: u0,
        total-voting-power: u0,
        status: "active",
        impact-level: impact-level,
        required-threshold: required-threshold,
        executed: false
      }
    )
    
    (map-set proposal-frames proposal-id
      {
        impact-assessment: impact-assessment,
        resource-allocation: resource-allocation,
        timeline: timeline,
        success-metrics: success-metrics
      }
    )
    
    ;; Update reputation
    (let
      (
        (reputation (get-user-reputation tx-sender))
      )
      (map-set user-reputation tx-sender
        (merge reputation {proposals-created: (+ (get proposals-created reputation) u1)})
      )
    )
    
    (var-set proposal-counter proposal-id)
    (ok proposal-id)
  )
)

(define-public (cast-vote (proposal-id uint) (vote-yes bool) (predicted-outcome bool))
  (let
    (
      (proposal-data (unwrap! (get-proposal proposal-id) err-not-found))
      (voter-power (calculate-voting-power tx-sender))
      (current-height block-height)
    )
    (asserts! (is-none (get-vote proposal-id tx-sender)) err-already-voted)
    (asserts! (>= current-height (get voting-start proposal-data)) err-proposal-closed)
    (asserts! (<= current-height (get voting-end proposal-data)) err-proposal-closed)
    (asserts! (> voter-power u0) err-unauthorized)
    
    ;; Record vote
    (map-set votes {proposal-id: proposal-id, voter: tx-sender}
      {
        vote: vote-yes,
        voting-power: voter-power,
        predicted-outcome: predicted-outcome,
        block-height: current-height
      }
    )
    
    ;; Update proposal vote counts
    (map-set proposals proposal-id
      (merge proposal-data
        {
          yes-votes: (if vote-yes (+ (get yes-votes proposal-data) voter-power) (get yes-votes proposal-data)),
          no-votes: (if vote-yes (get no-votes proposal-data) (+ (get no-votes proposal-data) voter-power)),
          total-voting-power: (+ (get total-voting-power proposal-data) voter-power)
        }
      )
    )
    
    ;; Update voter reputation
    (let
      (
        (reputation (get-user-reputation tx-sender))
      )
      (map-set user-reputation tx-sender
        (merge reputation {total-votes: (+ (get total-votes reputation) u1)})
      )
    )
    
    (ok true)
  )
)

(define-public (finalize-proposal (proposal-id uint))
  (let
    (
      (proposal-data (unwrap! (get-proposal proposal-id) err-not-found))
      (current-height block-height)
      (threshold-votes (* (get total-voting-power proposal-data) (get required-threshold proposal-data) (/ u1 u100)))
      (passed (>= (get yes-votes proposal-data) threshold-votes))
    )
    (asserts! (>= current-height (get voting-end proposal-data)) err-proposal-closed)
    (asserts! (not (get executed proposal-data)) err-proposal-closed)
    
    (map-set proposals proposal-id
      (merge proposal-data
        {
          status: (if passed "passed" "rejected"),
          executed: true
        }
      )
    )
    
    (ok passed)
  )
)

(define-public (update-discussion-score (user principal) (score-increase uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (let
      (
        (reputation (get-user-reputation user))
      )
      (map-set user-reputation user
        (merge reputation {discussion-score: (+ (get discussion-score reputation) score-increase)})
      )
      (ok true)
    )
  )
)

(define-public (update-prediction-accuracy (user principal) (successful bool))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (let
      (
        (reputation (get-user-reputation user))
      )
      (map-set user-reputation user
        (merge reputation 
          {
            successful-predictions: (if successful 
              (+ (get successful-predictions reputation) u1)
              (get successful-predictions reputation)
            ),
            accuracy-rating: (if successful
              (+ (get accuracy-rating reputation) u10)
              (get accuracy-rating reputation)
            )
          }
        )
      )
      (ok true)
    )
  )
)