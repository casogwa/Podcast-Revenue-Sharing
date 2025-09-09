;; Podcast Revenue Sharing Contract
;; Automatic distribution of ad revenue among hosts and contributors

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-percentage (err u103))
(define-constant err-insufficient-balance (err u104))
(define-constant err-already-exists (err u105))
(define-constant err-invalid-amount (err u106))
(define-constant err-percentage-overflow (err u107))

;; Data Variables
(define-data-var contract-active bool true)
(define-data-var total-revenue uint u0)
(define-data-var next-podcast-id uint u1)

;; Data Maps
(define-map podcasts
  { podcast-id: uint }
  {
    name: (string-ascii 100),
    creator: principal,
    active: bool,
    total-participants: uint,
    total-percentage: uint,
    revenue-pool: uint
  }
)

(define-map participants
  { podcast-id: uint, participant: principal }
  {
    role: (string-ascii 50),
    percentage: uint,
    earnings: uint,
    active: bool
  }
)

(define-map revenue-history
  { podcast-id: uint, revenue-id: uint }
  {
    amount: uint,
    timestamp: uint,
    distributed: bool
  }
)

(define-map podcast-revenue-counter
  { podcast-id: uint }
  { counter: uint }
)

;; Authorization functions
(define-private (is-contract-owner)
  (is-eq tx-sender contract-owner)
)

(define-private (is-podcast-creator (podcast-id uint))
  (match (map-get? podcasts { podcast-id: podcast-id })
    podcast (is-eq tx-sender (get creator podcast))
    false
  )
)

(define-private (is-participant (podcast-id uint))
  (is-some (map-get? participants { podcast-id: podcast-id, participant: tx-sender }))
)

;; Validation functions
(define-private (is-valid-percentage (percentage uint))
  (and (> percentage u0) (<= percentage u10000)) ;; 0.01% to 100% (basis points)
)

(define-private (podcast-exists (podcast-id uint))
  (is-some (map-get? podcasts { podcast-id: podcast-id }))
)

;; Helper functions
(define-private (get-revenue-counter (podcast-id uint))
  (default-to u0 
    (get counter (map-get? podcast-revenue-counter { podcast-id: podcast-id }))
  )
)

(define-private (increment-revenue-counter (podcast-id uint))
  (let ((current-counter (get-revenue-counter podcast-id)))
    (map-set podcast-revenue-counter 
      { podcast-id: podcast-id }
      { counter: (+ current-counter u1) }
    )
    (+ current-counter u1)
  )
)

;; Public functions

;; Create a new podcast
(define-public (create-podcast (name (string-ascii 100)))
  (let (
    (podcast-id (var-get next-podcast-id))
  )
    (asserts! (get contract-active (var-get contract-active)) err-unauthorized)
    (asserts! (> (len name) u0) err-invalid-amount)
    
    (map-set podcasts
      { podcast-id: podcast-id }
      {
        name: name,
        creator: tx-sender,
        active: true,
        total-participants: u0,
        total-percentage: u0,
        revenue-pool: u0
      }
    )
    
    (var-set next-podcast-id (+ podcast-id u1))
    (ok podcast-id)
  )
)

;; Add participant to podcast
(define-public (add-participant (podcast-id uint) (participant principal) 
                               (role (string-ascii 50)) (percentage uint))
  (let (
    (podcast (unwrap! (map-get? podcasts { podcast-id: podcast-id }) err-not-found))
    (current-total (get total-percentage podcast))
  )
    (asserts! (is-podcast-creator podcast-id) err-unauthorized)
    (asserts! (get active podcast) err-unauthorized)
    (asserts! (is-valid-percentage percentage) err-invalid-percentage)
    (asserts! (<= (+ current-total percentage) u10000) err-percentage-overflow)
    (asserts! (is-none (map-get? participants { podcast-id: podcast-id, participant: participant })) err-already-exists)
    
    (map-set participants
      { podcast-id: podcast-id, participant: participant }
      {
        role: role,
        percentage: percentage,
        earnings: u0,
        active: true
      }
    )
    
    (map-set podcasts
      { podcast-id: podcast-id }
      (merge podcast {
        total-participants: (+ (get total-participants podcast) u1),
        total-percentage: (+ current-total percentage)
      })
    )
    
    (ok true)
  )
)

;; Update participant percentage
(define-public (update-participant-percentage (podcast-id uint) (participant principal) (new-percentage uint))
  (let (
    (podcast (unwrap! (map-get? podcasts { podcast-id: podcast-id }) err-not-found))
    (participant-data (unwrap! (map-get? participants { podcast-id: podcast-id, participant: participant }) err-not-found))
    (current-total (get total-percentage podcast))
    (old-percentage (get percentage participant-data))
    (new-total (+ (- current-total old-percentage) new-percentage))
  )
    (asserts! (is-podcast-creator podcast-id) err-unauthorized)
    (asserts! (get active podcast) err-unauthorized)
    (asserts! (get active participant-data) err-unauthorized)
    (asserts! (is-valid-percentage new-percentage) err-invalid-percentage)
    (asserts! (<= new-total u10000) err-percentage-overflow)
    
    (map-set participants
      { podcast-id: podcast-id, participant: participant }
      (merge participant-data { percentage: new-percentage })
    )
    
    (map-set podcasts
      { podcast-id: podcast-id }
      (merge podcast { total-percentage: new-total })
    )
    
    (ok true)
  )
)

;; Add revenue to podcast
(define-public (add-revenue (podcast-id uint) (amount uint))
  (let (
    (podcast (unwrap! (map-get? podcasts { podcast-id: podcast-id }) err-not-found))
    (revenue-id (increment-revenue-counter podcast-id))
  )
    (asserts! (is-podcast-creator podcast-id) err-unauthorized)
    (asserts! (get active podcast) err-unauthorized)
    (asserts! (> amount u0) err-invalid-amount)
    
    (map-set revenue-history
      { podcast-id: podcast-id, revenue-id: revenue-id }
      {
        amount: amount,
        timestamp: block-height,
        distributed: false
      }
    )
    
    (map-set podcasts
      { podcast-id: podcast-id }
      (merge podcast { revenue-pool: (+ (get revenue-pool podcast) amount) })
    )
    
    (var-set total-revenue (+ (var-get total-revenue) amount))
    (ok revenue-id)
  )
)

;; Distribute revenue to all participants
(define-public (distribute-revenue (podcast-id uint))
  (let (
    (podcast (unwrap! (map-get? podcasts { podcast-id: podcast-id }) err-not-found))
    (revenue-pool (get revenue-pool podcast))
  )
    (asserts! (is-podcast-creator podcast-id) err-unauthorized)
    (asserts! (get active podcast) err-unauthorized)
    (asserts! (> revenue-pool u0) err-insufficient-balance)
    (asserts! (> (get total-percentage podcast) u0) err-invalid-percentage)
    
    (map-set podcasts
      { podcast-id: podcast-id }
      (merge podcast { revenue-pool: u0 })
    )
    
    (ok revenue-pool)
  )
)

;; Withdraw earnings for participant
(define-public (withdraw-earnings (podcast-id uint))
  (let (
    (participant-data (unwrap! (map-get? participants { podcast-id: podcast-id, participant: tx-sender }) err-not-found))
    (earnings (get earnings participant-data))
  )
    (asserts! (get active participant-data) err-unauthorized)
    (asserts! (> earnings u0) err-insufficient-balance)
    
    (map-set participants
      { podcast-id: podcast-id, participant: tx-sender }
      (merge participant-data { earnings: u0 })
    )
    
    (ok earnings)
  )
)

;; Calculate participant share
(define-public (calculate-share (podcast-id uint) (participant principal) (total-amount uint))
  (let (
    (participant-data (unwrap! (map-get? participants { podcast-id: podcast-id, participant: participant }) err-not-found))
    (percentage (get percentage participant-data))
  )
    (ok (/ (* total-amount percentage) u10000))
  )
)

;; Deactivate participant
(define-public (deactivate-participant (podcast-id uint) (participant principal))
  (let (
    (podcast (unwrap! (map-get? podcasts { podcast-id: podcast-id }) err-not-found))
    (participant-data (unwrap! (map-get? participants { podcast-id: podcast-id, participant: participant }) err-not-found))
  )
    (asserts! (is-podcast-creator podcast-id) err-unauthorized)
    (asserts! (get active podcast) err-unauthorized)
    
    (map-set participants
      { podcast-id: podcast-id, participant: participant }
      (merge participant-data { active: false })
    )
    
    (ok true)
  )
)

;; Read-only functions

;; Get podcast details
(define-read-only (get-podcast (podcast-id uint))
  (map-get? podcasts { podcast-id: podcast-id })
)

;; Get participant details
(define-read-only (get-participant (podcast-id uint) (participant principal))
  (map-get? participants { podcast-id: podcast-id, participant: participant })
)

;; Get revenue history
(define-read-only (get-revenue-entry (podcast-id uint) (revenue-id uint))
  (map-get? revenue-history { podcast-id: podcast-id, revenue-id: revenue-id })
)

;; Get contract stats
(define-read-only (get-contract-stats)
  {
    total-revenue: (var-get total-revenue),
    next-podcast-id: (var-get next-podcast-id),
    contract-active: (var-get contract-active)
  }
)

;; Admin functions

;; Toggle contract active status
(define-public (toggle-contract-status)
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (var-set contract-active (not (var-get contract-active)))
    (ok (var-get contract-active))
  )
)