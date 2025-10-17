;; Food Inventory Coordinator Contract
;; Manages food inventory across the distribution network with freshness tracking,
;; stock optimization, cold chain compliance, and waste minimization.

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-INVALID-PARAMS (err u102))
(define-constant ERR-INSUFFICIENT-QUANTITY (err u103))
(define-constant ERR-EXPIRED-ITEM (err u104))
(define-constant ERR-TEMPERATURE-VIOLATION (err u105))
(define-constant ERR-UNAUTHORIZED (err u106))

;; Data Variables
(define-data-var next-item-id uint u1)
(define-data-var next-supplier-id uint u1)
(define-data-var contract-active bool true)

;; Data Maps
;; Food inventory items with comprehensive tracking
(define-map inventory-items
  uint ;; item-id
  {
    supplier-id: uint,
    product-name: (string-ascii 64),
    category: (string-ascii 32),
    quantity: uint,
    unit-price: uint,
    production-date: uint,
    expiry-date: uint,
    temperature-requirement: uint, ;; Temperature in Celsius * 10 (for decimals)
    current-temperature: uint,
    location: (string-ascii 64),
    quality-grade: (string-ascii 16),
    organic-certified: bool,
    batch-number: (string-ascii 32),
    status: (string-ascii 16), ;; "available", "reserved", "expired", "recalled"
    created-at: uint
  }
)

;; Supplier information and credentials
(define-map suppliers
  uint ;; supplier-id
  {
    name: (string-ascii 64),
    wallet-address: principal,
    certification-level: (string-ascii 16),
    rating: uint, ;; 1-100 scale
    total-deliveries: uint,
    successful-deliveries: uint,
    joined-at: uint,
    is-active: bool
  }
)

;; Inventory reservations for order management
(define-map reservations
  uint ;; reservation-id
  {
    item-id: uint,
    buyer-address: principal,
    quantity-reserved: uint,
    reservation-date: uint,
    expiry-date: uint,
    status: (string-ascii 16) ;; "active", "fulfilled", "cancelled", "expired"
  }
)

;; Cold chain temperature logs
(define-map temperature-logs
  { item-id: uint, log-id: uint }
  {
    temperature: uint,
    recorded-at: uint,
    location: (string-ascii 64),
    recorder-address: principal
  }
)

;; Stock level alerts and optimization settings
(define-map stock-alerts
  uint ;; item-id
  {
    min-quantity: uint,
    optimal-quantity: uint,
    alert-threshold: uint,
    auto-reorder: bool,
    last-alert: uint
  }
)

;; Waste tracking for sustainability metrics
(define-map waste-records
  uint ;; waste-id
  {
    item-id: uint,
    quantity-wasted: uint,
    waste-reason: (string-ascii 64),
    disposal-method: (string-ascii 32),
    environmental-impact: uint,
    recorded-at: uint,
    recorded-by: principal
  }
)

;; Authorization for contract operations
(define-map authorized-operators principal bool)

;; Private Functions

;; Check if caller is authorized operator
(define-private (is-authorized (caller principal))
  (or 
    (is-eq caller CONTRACT-OWNER)
    (default-to false (map-get? authorized-operators caller))
  )
)

;; Calculate freshness score based on expiry date
(define-private (calculate-freshness-score (production-date uint) (expiry-date uint))
  (let (
    (total-shelf-life (- expiry-date production-date))
    (remaining-life (- expiry-date burn-block-height))
  )
    (if (> remaining-life u0)
      (* (/ remaining-life total-shelf-life) u100)
      u0
    )
  )
)

;; Validate temperature requirements
(define-private (is-temperature-compliant (required-temp uint) (current-temp uint))
  (let (
    (temp-variance u20) ;; Allow 2C variance (20 = 2.0C * 10)
  )
    (<= (if (> current-temp required-temp)
          (- current-temp required-temp)
          (- required-temp current-temp)
        ) temp-variance)
  )
)

;; Generate next item ID
(define-private (get-next-item-id)
  (let (
    (current-id (var-get next-item-id))
  )
    (var-set next-item-id (+ current-id u1))
    current-id
  )
)

;; Generate next supplier ID
(define-private (get-next-supplier-id)
  (let (
    (current-id (var-get next-supplier-id))
  )
    (var-set next-supplier-id (+ current-id u1))
    current-id
  )
)

;; Public Functions

;; Register new supplier
(define-public (register-supplier (name (string-ascii 64)) (certification-level (string-ascii 16)))
  (let (
    (supplier-id (get-next-supplier-id))
  )
    (map-set suppliers supplier-id {
      name: name,
      wallet-address: tx-sender,
      certification-level: certification-level,
      rating: u100,
      total-deliveries: u0,
      successful-deliveries: u0,
      joined-at: burn-block-height,
      is-active: true
    })
    (ok supplier-id)
  )
)

;; Add inventory item
(define-public (add-inventory-item 
  (supplier-id uint)
  (product-name (string-ascii 64))
  (category (string-ascii 32))
  (quantity uint)
  (unit-price uint)
  (production-date uint)
  (expiry-date uint)
  (temperature-requirement uint)
  (location (string-ascii 64))
  (quality-grade (string-ascii 16))
  (organic-certified bool)
  (batch-number (string-ascii 32))
)
  (let (
    (item-id (get-next-item-id))
    (supplier (map-get? suppliers supplier-id))
  )
    (asserts! (is-some supplier) ERR-NOT-FOUND)
    (asserts! (is-eq tx-sender (get wallet-address (unwrap-panic supplier))) ERR-UNAUTHORIZED)
    (asserts! (and (> quantity u0) (> unit-price u0)) ERR-INVALID-PARAMS)
    (asserts! (> expiry-date burn-block-height) ERR-EXPIRED-ITEM)
    
    (map-set inventory-items item-id {
      supplier-id: supplier-id,
      product-name: product-name,
      category: category,
      quantity: quantity,
      unit-price: unit-price,
      production-date: production-date,
      expiry-date: expiry-date,
      temperature-requirement: temperature-requirement,
      current-temperature: temperature-requirement,
      location: location,
      quality-grade: quality-grade,
      organic-certified: organic-certified,
      batch-number: batch-number,
      status: "available",
      created-at: burn-block-height
    })
    
    (ok item-id)
  )
)

;; Update item temperature (for cold chain monitoring)
(define-public (update-temperature (item-id uint) (new-temperature uint))
  (let (
    (item (map-get? inventory-items item-id))
  )
    (asserts! (is-some item) ERR-NOT-FOUND)
    (asserts! (is-authorized tx-sender) ERR-UNAUTHORIZED)
    
    (let (
      (item-data (unwrap-panic item))
      (temp-compliant (is-temperature-compliant 
        (get temperature-requirement item-data) 
        new-temperature
      ))
    )
      ;; Update item temperature
      (map-set inventory-items item-id 
        (merge item-data { current-temperature: new-temperature })
      )
      
      ;; Log temperature reading
      (map-set temperature-logs 
        { item-id: item-id, log-id: burn-block-height }
        {
          temperature: new-temperature,
          recorded-at: burn-block-height,
          location: (get location item-data),
          recorder-address: tx-sender
        }
      )
      
      ;; Return temperature compliance status
      (ok temp-compliant)
    )
  )
)

;; Reserve inventory for purchase
(define-public (reserve-inventory (item-id uint) (quantity uint))
  (let (
    (item (map-get? inventory-items item-id))
  )
    (asserts! (is-some item) ERR-NOT-FOUND)
    
    (let (
      (item-data (unwrap-panic item))
      (available-quantity (get quantity item-data))
    )
      (asserts! (>= available-quantity quantity) ERR-INSUFFICIENT-QUANTITY)
      (asserts! (is-eq (get status item-data) "available") ERR-INVALID-PARAMS)
      (asserts! (> (get expiry-date item-data) burn-block-height) ERR-EXPIRED-ITEM)
      
      ;; Update item quantity
      (map-set inventory-items item-id 
        (merge item-data { 
          quantity: (- available-quantity quantity),
          status: (if (is-eq (- available-quantity quantity) u0) "reserved" "available")
        })
      )
      
      ;; Create reservation record
      (map-set reservations burn-block-height {
        item-id: item-id,
        buyer-address: tx-sender,
        quantity-reserved: quantity,
        reservation-date: burn-block-height,
        expiry-date: (+ burn-block-height u144), ;; 24 hours in blocks
        status: "active"
      })
      
      (ok true)
    )
  )
)

;; Track waste for sustainability reporting
(define-public (record-waste 
  (item-id uint)
  (quantity-wasted uint)
  (waste-reason (string-ascii 64))
  (disposal-method (string-ascii 32))
  (environmental-impact uint)
)
  (begin
    (asserts! (is-authorized tx-sender) ERR-UNAUTHORIZED)
    (asserts! (> quantity-wasted u0) ERR-INVALID-PARAMS)
    
    (map-set waste-records burn-block-height {
      item-id: item-id,
      quantity-wasted: quantity-wasted,
      waste-reason: waste-reason,
      disposal-method: disposal-method,
      environmental-impact: environmental-impact,
      recorded-at: burn-block-height,
      recorded-by: tx-sender
    })
    
    (ok true)
  )
)

;; Set stock alert thresholds
(define-public (set-stock-alert 
  (item-id uint)
  (min-quantity uint)
  (optimal-quantity uint)
  (auto-reorder bool)
)
  (begin
    (asserts! (is-authorized tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-some (map-get? inventory-items item-id)) ERR-NOT-FOUND)
    
    (map-set stock-alerts item-id {
      min-quantity: min-quantity,
      optimal-quantity: optimal-quantity,
      alert-threshold: min-quantity,
      auto-reorder: auto-reorder,
      last-alert: u0
    })
    
    (ok true)
  )
)

;; Authorize operator
(define-public (authorize-operator (operator principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (map-set authorized-operators operator true)
    (ok true)
  )
)

;; Read-only Functions

;; Get item details
(define-read-only (get-item (item-id uint))
  (map-get? inventory-items item-id)
)

;; Get supplier information
(define-read-only (get-supplier (supplier-id uint))
  (map-get? suppliers supplier-id)
)

;; Get inventory by category
(define-read-only (get-freshness-score (item-id uint))
  (match (map-get? inventory-items item-id)
    item-data (ok (calculate-freshness-score 
      (get production-date item-data)
      (get expiry-date item-data)
    ))
    ERR-NOT-FOUND
  )
)

;; Check temperature compliance
(define-read-only (check-temperature-compliance (item-id uint))
  (match (map-get? inventory-items item-id)
    item-data (ok (is-temperature-compliant
      (get temperature-requirement item-data)
      (get current-temperature item-data)
    ))
    ERR-NOT-FOUND
  )
)

