;; Route Optimization Engine
;; Optimize shipping routes and delivery schedules with fuel efficiency and cost optimization

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-INVALID-INPUT (err u400))
(define-constant ERR-ALREADY-EXISTS (err u409))
(define-constant ERR-INSUFFICIENT-BALANCE (err u402))

;; Data Variables
(define-data-var route-counter uint u0)
(define-data-var optimization-fee uint u1000000) ;; 1 STX in microSTX
(define-data-var platform-enabled bool true)

;; Data Maps
(define-map routes
  uint
  {
    origin: (string-ascii 50),
    destination: (string-ascii 50),
    distance: uint,
    fuel-cost: uint,
    estimated-time: uint,
    transport-mode: (string-ascii 20),
    status: (string-ascii 20),
    created-by: principal,
    created-at: uint,
    optimized: bool
  }
)

(define-map route-optimization
  uint
  {
    original-cost: uint,
    optimized-cost: uint,
    fuel-efficiency: uint,
    co2-emissions: uint,
    optimization-score: uint,
    traffic-factor: uint,
    weather-factor: uint,
    optimized-at: uint
  }
)

(define-map user-stats
  principal
  {
    total-routes: uint,
    optimized-routes: uint,
    total-savings: uint,
    last-activity: uint
  }
)

(define-map transport-modes
  (string-ascii 20)
  {
    base-cost-per-km: uint,
    fuel-efficiency: uint,
    co2-per-km: uint,
    max-capacity: uint,
    enabled: bool
  }
)

;; Initialize transport modes
(map-set transport-modes "truck" {
  base-cost-per-km: u50,
  fuel-efficiency: u8,
  co2-per-km: u150,
  max-capacity: u25000,
  enabled: true
})

(map-set transport-modes "rail" {
  base-cost-per-km: u30,
  fuel-efficiency: u25,
  co2-per-km: u45,
  max-capacity: u100000,
  enabled: true
})

(map-set transport-modes "air" {
  base-cost-per-km: u200,
  fuel-efficiency: u3,
  co2-per-km: u500,
  max-capacity: u50000,
  enabled: true
})

(map-set transport-modes "ship" {
  base-cost-per-km: u20,
  fuel-efficiency: u40,
  co2-per-km: u30,
  max-capacity: u500000,
  enabled: true
})

;; Private Functions
(define-private (calculate-base-cost (distance uint) (transport-mode (string-ascii 20)))
  (match (map-get? transport-modes transport-mode)
    mode-data (* distance (get base-cost-per-km mode-data))
    u0
  )
)

(define-private (calculate-fuel-efficiency (distance uint) (transport-mode (string-ascii 20)))
  (match (map-get? transport-modes transport-mode)
    mode-data (* distance (get fuel-efficiency mode-data))
    u0
  )
)

(define-private (calculate-emissions (distance uint) (transport-mode (string-ascii 20)))
  (match (map-get? transport-modes transport-mode)
    mode-data (* distance (get co2-per-km mode-data))
    u0
  )
)

(define-private (update-user-stats (user principal) (savings uint))
  (let ((current-stats (default-to {
    total-routes: u0,
    optimized-routes: u0,
    total-savings: u0,
    last-activity: u0
  } (map-get? user-stats user))))
    (map-set user-stats user {
      total-routes: (+ (get total-routes current-stats) u1),
      optimized-routes: (+ (get optimized-routes current-stats) u1),
      total-savings: (+ (get total-savings current-stats) savings),
      last-activity: burn-block-height
    })
  )
)

;; Public Functions
(define-public (create-route (origin (string-ascii 50)) (destination (string-ascii 50)) 
                           (distance uint) (transport-mode (string-ascii 20)))
  (let ((route-id (var-get route-counter))
        (base-cost (calculate-base-cost distance transport-mode)))
    (asserts! (var-get platform-enabled) ERR-UNAUTHORIZED)
    (asserts! (> distance u0) ERR-INVALID-INPUT)
    (asserts! (> (len origin) u0) ERR-INVALID-INPUT)
    (asserts! (> (len destination) u0) ERR-INVALID-INPUT)
    (asserts! (is-some (map-get? transport-modes transport-mode)) ERR-NOT-FOUND)
    
    (map-set routes route-id {
      origin: origin,
      destination: destination,
      distance: distance,
      fuel-cost: base-cost,
      estimated-time: (/ distance u60), ;; rough estimate
      transport-mode: transport-mode,
      status: "created",
      created-by: tx-sender,
      created-at: burn-block-height,
      optimized: false
    })
    
    (var-set route-counter (+ route-id u1))
    (ok route-id)
  )
)

(define-public (optimize-route (route-id uint) (traffic-factor uint) (weather-factor uint))
  (let ((route-data (unwrap! (map-get? routes route-id) ERR-NOT-FOUND))
        (original-cost (get fuel-cost route-data))
        (distance (get distance route-data))
        (transport-mode (get transport-mode route-data)))
    
    (asserts! (var-get platform-enabled) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get created-by route-data) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (not (get optimized route-data)) ERR-ALREADY-EXISTS)
    (asserts! (<= traffic-factor u200) ERR-INVALID-INPUT) ;; max 200% traffic factor
    (asserts! (<= weather-factor u150) ERR-INVALID-INPUT) ;; max 150% weather factor
    
    ;; Pay optimization fee
    (try! (stx-transfer? (var-get optimization-fee) tx-sender CONTRACT-OWNER))
    
    ;; Calculate optimized metrics
    (let ((traffic-multiplier (/ traffic-factor u100))
          (weather-multiplier (/ weather-factor u100))
          (base-efficiency (calculate-fuel-efficiency distance transport-mode))
          (optimized-cost (/ (* original-cost (+ traffic-factor weather-factor)) u200))
          (savings (- original-cost optimized-cost))
          (co2-emissions (calculate-emissions distance transport-mode))
          (optimization-score (if (> savings u0) (/ (* savings u100) original-cost) u0)))
      
      ;; Update route optimization data
      (map-set route-optimization route-id {
        original-cost: original-cost,
        optimized-cost: optimized-cost,
        fuel-efficiency: base-efficiency,
        co2-emissions: co2-emissions,
        optimization-score: optimization-score,
        traffic-factor: traffic-factor,
        weather-factor: weather-factor,
        optimized-at: burn-block-height
      })
      
      ;; Update route status
      (map-set routes route-id (merge route-data {
        status: "optimized",
        optimized: true,
        fuel-cost: optimized-cost
      }))
      
      ;; Update user statistics
      (update-user-stats tx-sender savings)
      
      (ok {
        route-id: route-id,
        original-cost: original-cost,
        optimized-cost: optimized-cost,
        savings: savings,
        optimization-score: optimization-score
      })
    )
  )
)

(define-public (update-transport-mode (mode (string-ascii 20)) (cost-per-km uint) 
                                    (fuel-efficiency uint) (co2-per-km uint) (max-capacity uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (> cost-per-km u0) ERR-INVALID-INPUT)
    (asserts! (> fuel-efficiency u0) ERR-INVALID-INPUT)
    
    (map-set transport-modes mode {
      base-cost-per-km: cost-per-km,
      fuel-efficiency: fuel-efficiency,
      co2-per-km: co2-per-km,
      max-capacity: max-capacity,
      enabled: true
    })
    
    (ok true)
  )
)

(define-public (toggle-platform (enabled bool))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (var-set platform-enabled enabled)
    (ok enabled)
  )
)

(define-public (set-optimization-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (var-set optimization-fee new-fee)
    (ok new-fee)
  )
)

;; Read-only functions
(define-read-only (get-route (route-id uint))
  (map-get? routes route-id)
)

(define-read-only (get-route-optimization (route-id uint))
  (map-get? route-optimization route-id)
)

(define-read-only (get-user-stats (user principal))
  (map-get? user-stats user)
)

(define-read-only (get-transport-mode (mode (string-ascii 20)))
  (map-get? transport-modes mode)
)

(define-read-only (get-route-counter)
  (var-get route-counter)
)

(define-read-only (get-optimization-fee)
  (var-get optimization-fee)
)

(define-read-only (is-platform-enabled)
  (var-get platform-enabled)
)

