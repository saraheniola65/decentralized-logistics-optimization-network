;; Warehouse Coordination System
;; Coordinate warehouse operations and inventory management with storage optimization

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-INVALID-INPUT (err u400))
(define-constant ERR-ALREADY-EXISTS (err u409))
(define-constant ERR-INSUFFICIENT-CAPACITY (err u402))
(define-constant ERR-INVALID-OPERATION (err u403))

;; Data Variables
(define-data-var warehouse-counter uint u0)
(define-data-var inventory-counter uint u0)
(define-data-var fulfillment-counter uint u0)
(define-data-var management-fee uint u500000) ;; 0.5 STX in microSTX
(define-data-var system-enabled bool true)

;; Data Maps
(define-map warehouses
  uint
  {
    name: (string-ascii 100),
    location: (string-ascii 100),
    total-capacity: uint,
    used-capacity: uint,
    available-capacity: uint,
    storage-cost-per-unit: uint,
    operator: principal,
    status: (string-ascii 20),
    created-at: uint,
    last-updated: uint
  }
)

(define-map inventory-items
  uint
  {
    sku: (string-ascii 50),
    product-name: (string-ascii 100),
    warehouse-id: uint,
    quantity: uint,
    unit-size: uint,
    storage-type: (string-ascii 30),
    owner: principal,
    arrival-date: uint,
    expiry-date: uint,
    status: (string-ascii 20)
  }
)

(define-map fulfillment-orders
  uint
  {
    warehouse-id: uint,
    inventory-id: uint,
    quantity-requested: uint,
    quantity-fulfilled: uint,
    requester: principal,
    priority: uint,
    status: (string-ascii 20),
    created-at: uint,
    fulfilled-at: uint,
    estimated-completion: uint
  }
)

(define-map warehouse-stats
  uint
  {
    total-items-stored: uint,
    total-items-fulfilled: uint,
    revenue-generated: uint,
    utilization-rate: uint,
    last-activity: uint
  }
)

(define-map storage-zones
  { warehouse-id: uint, zone-id: uint }
  {
    zone-name: (string-ascii 50),
    storage-type: (string-ascii 30),
    capacity: uint,
    used-capacity: uint,
    temperature-controlled: bool,
    security-level: uint,
    cost-multiplier: uint
  }
)

(define-map user-warehouse-access
  { user: principal, warehouse-id: uint }
  {
    access-level: (string-ascii 20),
    granted-by: principal,
    granted-at: uint,
    expires-at: uint
  }
)

;; Private Functions
(define-private (calculate-storage-cost (warehouse-id uint) (quantity uint) (unit-size uint))
  (match (map-get? warehouses warehouse-id)
    warehouse-data (* (* quantity unit-size) (get storage-cost-per-unit warehouse-data))
    u0
  )
)

(define-private (update-warehouse-capacity (warehouse-id uint) (capacity-change int))
  (match (map-get? warehouses warehouse-id)
    warehouse-data
    (let ((new-used-capacity (if (> capacity-change 0)
                               (+ (get used-capacity warehouse-data) (to-uint capacity-change))
                               (- (get used-capacity warehouse-data) (to-uint (* capacity-change -1)))))
          (new-available-capacity (- (get total-capacity warehouse-data) new-used-capacity)))
      (map-set warehouses warehouse-id (merge warehouse-data {
        used-capacity: new-used-capacity,
        available-capacity: new-available-capacity,
        last-updated: burn-block-height
      }))
      true
    )
    false
  )
)

(define-private (update-warehouse-stats (warehouse-id uint) (items-change uint) (revenue-change uint))
  (let ((current-stats (default-to {
    total-items-stored: u0,
    total-items-fulfilled: u0,
    revenue-generated: u0,
    utilization-rate: u0,
    last-activity: u0
  } (map-get? warehouse-stats warehouse-id))))
    (map-set warehouse-stats warehouse-id {
      total-items-stored: (+ (get total-items-stored current-stats) items-change),
      total-items-fulfilled: (get total-items-fulfilled current-stats),
      revenue-generated: (+ (get revenue-generated current-stats) revenue-change),
      utilization-rate: (get utilization-rate current-stats),
      last-activity: burn-block-height
    })
  )
)

(define-private (calculate-utilization-rate (used-capacity uint) (total-capacity uint))
  (if (> total-capacity u0)
    (/ (* used-capacity u100) total-capacity)
    u0
  )
)

;; Public Functions
(define-public (create-warehouse (name (string-ascii 100)) (location (string-ascii 100)) 
                                (total-capacity uint) (storage-cost-per-unit uint))
  (let ((warehouse-id (var-get warehouse-counter)))
    (asserts! (var-get system-enabled) ERR-UNAUTHORIZED)
    (asserts! (> (len name) u0) ERR-INVALID-INPUT)
    (asserts! (> (len location) u0) ERR-INVALID-INPUT)
    (asserts! (> total-capacity u0) ERR-INVALID-INPUT)
    (asserts! (> storage-cost-per-unit u0) ERR-INVALID-INPUT)
    
    (map-set warehouses warehouse-id {
      name: name,
      location: location,
      total-capacity: total-capacity,
      used-capacity: u0,
      available-capacity: total-capacity,
      storage-cost-per-unit: storage-cost-per-unit,
      operator: tx-sender,
      status: "active",
      created-at: burn-block-height,
      last-updated: burn-block-height
    })
    
    (map-set warehouse-stats warehouse-id {
      total-items-stored: u0,
      total-items-fulfilled: u0,
      revenue-generated: u0,
      utilization-rate: u0,
      last-activity: burn-block-height
    })
    
    (var-set warehouse-counter (+ warehouse-id u1))
    (ok warehouse-id)
  )
)

(define-public (add-inventory (warehouse-id uint) (sku (string-ascii 50)) (product-name (string-ascii 100))
                             (quantity uint) (unit-size uint) (storage-type (string-ascii 30))
                             (expiry-date uint))
  (let ((inventory-id (var-get inventory-counter))
        (warehouse-data (unwrap! (map-get? warehouses warehouse-id) ERR-NOT-FOUND))
        (required-space (* quantity unit-size))
        (storage-cost (calculate-storage-cost warehouse-id quantity unit-size)))
    
    (asserts! (var-get system-enabled) ERR-UNAUTHORIZED)
    (asserts! (> (len sku) u0) ERR-INVALID-INPUT)
    (asserts! (> quantity u0) ERR-INVALID-INPUT)
    (asserts! (> unit-size u0) ERR-INVALID-INPUT)
    (asserts! (>= (get available-capacity warehouse-data) required-space) ERR-INSUFFICIENT-CAPACITY)
    
    ;; Pay storage fee
    (try! (stx-transfer? storage-cost tx-sender (get operator warehouse-data)))
    
    ;; Add inventory item
    (map-set inventory-items inventory-id {
      sku: sku,
      product-name: product-name,
      warehouse-id: warehouse-id,
      quantity: quantity,
      unit-size: unit-size,
      storage-type: storage-type,
      owner: tx-sender,
      arrival-date: burn-block-height,
      expiry-date: expiry-date,
      status: "stored"
    })
    
    ;; Update warehouse capacity
    (update-warehouse-capacity warehouse-id (to-int required-space))
    
    ;; Update warehouse statistics
    (update-warehouse-stats warehouse-id quantity storage-cost)
    
    (var-set inventory-counter (+ inventory-id u1))
    (ok inventory-id)
  )
)

(define-public (create-fulfillment-order (warehouse-id uint) (inventory-id uint) 
                                        (quantity-requested uint) (priority uint))
  (let ((fulfillment-id (var-get fulfillment-counter))
        (inventory-data (unwrap! (map-get? inventory-items inventory-id) ERR-NOT-FOUND))
        (warehouse-data (unwrap! (map-get? warehouses warehouse-id) ERR-NOT-FOUND)))
    
    (asserts! (var-get system-enabled) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get warehouse-id inventory-data) warehouse-id) ERR-INVALID-INPUT)
    (asserts! (> quantity-requested u0) ERR-INVALID-INPUT)
    (asserts! (<= quantity-requested (get quantity inventory-data)) ERR-INVALID-INPUT)
    (asserts! (<= priority u5) ERR-INVALID-INPUT) ;; Priority 1-5
    
    ;; Pay management fee
    (try! (stx-transfer? (var-get management-fee) tx-sender CONTRACT-OWNER))
    
    (map-set fulfillment-orders fulfillment-id {
      warehouse-id: warehouse-id,
      inventory-id: inventory-id,
      quantity-requested: quantity-requested,
      quantity-fulfilled: u0,
      requester: tx-sender,
      priority: priority,
      status: "pending",
      created-at: burn-block-height,
      fulfilled-at: u0,
      estimated-completion: (+ burn-block-height u10) ;; rough estimate
    })
    
    (var-set fulfillment-counter (+ fulfillment-id u1))
    (ok fulfillment-id)
  )
)

(define-public (fulfill-order (fulfillment-id uint) (quantity-to-fulfill uint))
  (let ((fulfillment-data (unwrap! (map-get? fulfillment-orders fulfillment-id) ERR-NOT-FOUND))
        (inventory-data (unwrap! (map-get? inventory-items (get inventory-id fulfillment-data)) ERR-NOT-FOUND))
        (warehouse-data (unwrap! (map-get? warehouses (get warehouse-id fulfillment-data)) ERR-NOT-FOUND)))
    
    (asserts! (var-get system-enabled) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get operator warehouse-data) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status fulfillment-data) "pending") ERR-INVALID-OPERATION)
    (asserts! (> quantity-to-fulfill u0) ERR-INVALID-INPUT)
    (asserts! (<= quantity-to-fulfill (get quantity-requested fulfillment-data)) ERR-INVALID-INPUT)
    (asserts! (<= quantity-to-fulfill (get quantity inventory-data)) ERR-INVALID-INPUT)
    
    ;; Update fulfillment order
    (let ((new-quantity-fulfilled (+ (get quantity-fulfilled fulfillment-data) quantity-to-fulfill))
          (new-status (if (>= new-quantity-fulfilled (get quantity-requested fulfillment-data)) "completed" "partial")))
      
      (map-set fulfillment-orders fulfillment-id (merge fulfillment-data {
        quantity-fulfilled: new-quantity-fulfilled,
        status: new-status,
        fulfilled-at: burn-block-height
      }))
      
      ;; Update inventory quantity
      (let ((new-inventory-quantity (- (get quantity inventory-data) quantity-to-fulfill))
            (freed-space (* quantity-to-fulfill (get unit-size inventory-data))))
        
        (map-set inventory-items (get inventory-id fulfillment-data) (merge inventory-data {
          quantity: new-inventory-quantity,
          status: (if (is-eq new-inventory-quantity u0) "fulfilled" "partial")
        }))
        
        ;; Update warehouse capacity
        (update-warehouse-capacity (get warehouse-id fulfillment-data) (- 0 (to-int freed-space)))
        
        ;; Update statistics
        (let ((current-stats (unwrap! (map-get? warehouse-stats (get warehouse-id fulfillment-data)) ERR-NOT-FOUND)))
          (map-set warehouse-stats (get warehouse-id fulfillment-data) (merge current-stats {
            total-items-fulfilled: (+ (get total-items-fulfilled current-stats) quantity-to-fulfill),
            last-activity: burn-block-height
          }))
        )
      )
    )
    
    (ok {
      fulfillment-id: fulfillment-id,
      quantity-fulfilled: quantity-to-fulfill,
      remaining-quantity: (- (get quantity-requested fulfillment-data) 
                            (+ (get quantity-fulfilled fulfillment-data) quantity-to-fulfill))
    })
  )
)

(define-public (create-storage-zone (warehouse-id uint) (zone-name (string-ascii 50)) 
                                   (storage-type (string-ascii 30)) (capacity uint)
                                   (temperature-controlled bool) (security-level uint))
  (let ((warehouse-data (unwrap! (map-get? warehouses warehouse-id) ERR-NOT-FOUND))
        (zone-id u1)) ;; simplified zone counter
    
    (asserts! (var-get system-enabled) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get operator warehouse-data) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (> (len zone-name) u0) ERR-INVALID-INPUT)
    (asserts! (> capacity u0) ERR-INVALID-INPUT)
    (asserts! (<= security-level u10) ERR-INVALID-INPUT)
    
    (map-set storage-zones { warehouse-id: warehouse-id, zone-id: zone-id } {
      zone-name: zone-name,
      storage-type: storage-type,
      capacity: capacity,
      used-capacity: u0,
      temperature-controlled: temperature-controlled,
      security-level: security-level,
      cost-multiplier: (if temperature-controlled u150 u100) ;; 1.5x for temp controlled
    })
    
    (ok zone-id)
  )
)

(define-public (grant-warehouse-access (warehouse-id uint) (user principal) (access-level (string-ascii 20)) (expires-at uint))
  (let ((warehouse-data (unwrap! (map-get? warehouses warehouse-id) ERR-NOT-FOUND)))
    (asserts! (var-get system-enabled) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get operator warehouse-data) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (> (len access-level) u0) ERR-INVALID-INPUT)
    (asserts! (> expires-at burn-block-height) ERR-INVALID-INPUT)
    
    (map-set user-warehouse-access { user: user, warehouse-id: warehouse-id } {
      access-level: access-level,
      granted-by: tx-sender,
      granted-at: burn-block-height,
      expires-at: expires-at
    })
    
    (ok true)
  )
)

(define-public (set-management-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (var-set management-fee new-fee)
    (ok new-fee)
  )
)

(define-public (toggle-system (enabled bool))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (var-set system-enabled enabled)
    (ok enabled)
  )
)

;; Read-only functions
(define-read-only (get-warehouse (warehouse-id uint))
  (map-get? warehouses warehouse-id)
)

(define-read-only (get-inventory-item (inventory-id uint))
  (map-get? inventory-items inventory-id)
)

(define-read-only (get-fulfillment-order (fulfillment-id uint))
  (map-get? fulfillment-orders fulfillment-id)
)

(define-read-only (get-warehouse-stats (warehouse-id uint))
  (map-get? warehouse-stats warehouse-id)
)

(define-read-only (get-storage-zone (warehouse-id uint) (zone-id uint))
  (map-get? storage-zones { warehouse-id: warehouse-id, zone-id: zone-id })
)

(define-read-only (get-user-access (user principal) (warehouse-id uint))
  (map-get? user-warehouse-access { user: user, warehouse-id: warehouse-id })
)

(define-read-only (get-warehouse-utilization (warehouse-id uint))
  (match (map-get? warehouses warehouse-id)
    warehouse-data (calculate-utilization-rate (get used-capacity warehouse-data) (get total-capacity warehouse-data))
    u0
  )
)

(define-read-only (get-counters)
  {
    warehouses: (var-get warehouse-counter),
    inventory: (var-get inventory-counter),
    fulfillments: (var-get fulfillment-counter)
  }
)

(define-read-only (get-management-fee)
  (var-get management-fee)
)

(define-read-only (is-system-enabled)
  (var-get system-enabled)
)

