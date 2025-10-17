;; Pricing Optimization Engine Contract
;; Manages dynamic pricing, market analysis, bulk purchasing coordination,
;; and cost efficiency optimization for the food distribution network.

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u200))
(define-constant ERR-NOT-FOUND (err u201))
(define-constant ERR-INVALID-PARAMS (err u202))
(define-constant ERR-INSUFFICIENT-FUNDS (err u203))
(define-constant ERR-UNAUTHORIZED (err u204))
(define-constant ERR-PRICE-TOO-LOW (err u205))
(define-constant ERR-MARKET-CLOSED (err u206))
(define-constant MAX-PRICE-VARIANCE u50) ;; 50% max price variance
(define-constant BULK-DISCOUNT-THRESHOLD u1000) ;; Minimum quantity for bulk pricing

;; Data Variables
(define-data-var next-pricing-id uint u1)
(define-data-var next-contract-id uint u1)
(define-data-var market-active bool true)
(define-data-var base-commission-rate uint u300) ;; 3% in basis points

;; Data Maps
;; Dynamic pricing rules and market conditions
(define-map pricing-rules
  uint ;; rule-id
  {
    product-category: (string-ascii 32),
    base-price: uint,
    demand-multiplier: uint, ;; Multiplier based on demand (100 = 1.0x)
    supply-multiplier: uint, ;; Multiplier based on supply (100 = 1.0x)
    seasonal-factor: uint, ;; Seasonal price adjustment (100 = 1.0x)
    quality-premium: uint, ;; Premium for high-quality items
    freshness-discount: uint, ;; Discount for items nearing expiry
    bulk-discount-rate: uint, ;; Bulk purchase discount percentage
    min-price: uint,
    max-price: uint,
    is-active: bool,
    created-at: uint,
    updated-at: uint
  }
)

;; Market demand and supply tracking
(define-map market-conditions
  (string-ascii 32) ;; product-category
  {
    current-demand: uint,
    current-supply: uint,
    average-price: uint,
    price-trend: (string-ascii 16), ;; "rising", "falling", "stable"
    volatility-index: uint, ;; Market volatility measure
    last-updated: uint,
    weekly-volume: uint,
    monthly-volume: uint
  }
)

;; Bulk purchase contracts and negotiations
(define-map bulk-contracts
  uint ;; contract-id
  {
    buyer-address: principal,
    seller-address: principal,
    product-category: (string-ascii 32),
    quantity: uint,
    unit-price: uint,
    total-value: uint,
    delivery-date: uint,
    contract-status: (string-ascii 16), ;; "pending", "active", "fulfilled", "cancelled"
    payment-terms: (string-ascii 32),
    quality-requirements: (string-ascii 64),
    penalty-clause: uint,
    created-at: uint
  }
)

;; Price history for market analysis
(define-map price-history
  { category: (string-ascii 32), timestamp: uint }
  {
    price: uint,
    volume: uint,
    transaction-count: uint,
    market-maker: principal,
    price-source: (string-ascii 16) ;; "auction", "direct", "bulk"
  }
)

;; Supplier pricing strategies and preferences
(define-map supplier-strategies
  principal ;; supplier-address
  {
    pricing-model: (string-ascii 16), ;; "fixed", "dynamic", "auction"
    min-margin: uint,
    preferred-buyers: (list 10 principal),
    volume-tiers: (list 5 uint),
    tier-discounts: (list 5 uint),
    payment-terms: (string-ascii 32),
    auto-pricing: bool
  }
)

;; Revenue optimization metrics
(define-map revenue-metrics
  principal ;; participant-address
  {
    total-revenue: uint,
    total-cost: uint,
    gross-margin: uint,
    transaction-count: uint,
    average-order-value: uint,
    customer-satisfaction: uint,
    retention-rate: uint,
    last-updated: uint
  }
)

;; Authorized pricing operators
(define-map authorized-pricing-operators principal bool)

;; Private Functions

;; Check if caller is authorized for pricing operations
(define-private (is-pricing-authorized (caller principal))
  (or 
    (is-eq caller CONTRACT-OWNER)
    (default-to false (map-get? authorized-pricing-operators caller))
  )
)

;; Calculate dynamic price based on market conditions
(define-private (calculate-dynamic-price 
  (base-price uint) 
  (demand-factor uint) 
  (supply-factor uint) 
  (quality-premium uint)
)
  (let (
    (demand-adjusted (* base-price (/ demand-factor u100)))
    (supply-adjusted (* demand-adjusted (/ supply-factor u100)))
    (final-price (+ supply-adjusted quality-premium))
  )
    final-price
  )
)

;; Calculate bulk discount based on quantity
(define-private (calculate-bulk-discount (quantity uint) (unit-price uint) (discount-rate uint))
  (if (>= quantity BULK-DISCOUNT-THRESHOLD)
    (let (
      (discount-amount (* (* quantity unit-price) (/ discount-rate u10000)))
      (discounted-total (- (* quantity unit-price) discount-amount))
    )
      (/ discounted-total quantity)
    )
    unit-price
  )
)

;; Validate price within acceptable range
(define-private (is-price-valid (price uint) (base-price uint))
  (let (
    (max-variance (/ (* base-price MAX-PRICE-VARIANCE) u100))
    (min-price (- base-price max-variance))
    (max-price (+ base-price max-variance))
  )
    (and (>= price min-price) (<= price max-price))
  )
)

;; Generate next pricing rule ID
(define-private (get-next-pricing-id)
  (let (
    (current-id (var-get next-pricing-id))
  )
    (var-set next-pricing-id (+ current-id u1))
    current-id
  )
)

;; Generate next contract ID
(define-private (get-next-contract-id)
  (let (
    (current-id (var-get next-contract-id))
  )
    (var-set next-contract-id (+ current-id u1))
    current-id
  )
)

;; Public Functions

;; Create pricing rule for product category
(define-public (create-pricing-rule 
  (product-category (string-ascii 32))
  (base-price uint)
  (demand-multiplier uint)
  (supply-multiplier uint)
  (bulk-discount-rate uint)
  (min-price uint)
  (max-price uint)
)
  (let (
    (rule-id (get-next-pricing-id))
  )
    (asserts! (is-pricing-authorized tx-sender) ERR-UNAUTHORIZED)
    (asserts! (and (> base-price u0) (> max-price min-price)) ERR-INVALID-PARAMS)
    (asserts! (var-get market-active) ERR-MARKET-CLOSED)
    
    (map-set pricing-rules rule-id {
      product-category: product-category,
      base-price: base-price,
      demand-multiplier: demand-multiplier,
      supply-multiplier: supply-multiplier,
      seasonal-factor: u100,
      quality-premium: u0,
      freshness-discount: u0,
      bulk-discount-rate: bulk-discount-rate,
      min-price: min-price,
      max-price: max-price,
      is-active: true,
      created-at: burn-block-height,
      updated-at: burn-block-height
    })
    
    (ok rule-id)
  )
)

;; Update market conditions for a product category
(define-public (update-market-conditions 
  (category (string-ascii 32))
  (demand uint)
  (supply uint)
  (average-price uint)
  (weekly-volume uint)
)
  (begin
    (asserts! (is-pricing-authorized tx-sender) ERR-UNAUTHORIZED)
    (asserts! (and (> demand u0) (> supply u0) (> average-price u0)) ERR-INVALID-PARAMS)
    
    (let (
      (existing-conditions (map-get? market-conditions category))
      (price-trend (if (is-some existing-conditions)
        (let (
          (prev-price (get average-price (unwrap-panic existing-conditions)))
        )
          (if (> average-price (+ prev-price (/ prev-price u20)))
            "rising"
            (if (< average-price (- prev-price (/ prev-price u20)))
              "falling"
              "stable"
            )
          )
        )
        "stable"
      ))
    )
      (map-set market-conditions category {
        current-demand: demand,
        current-supply: supply,
        average-price: average-price,
        price-trend: price-trend,
        volatility-index: (/ (* (- demand supply) u100) (+ demand supply)),
        last-updated: burn-block-height,
        weekly-volume: weekly-volume,
        monthly-volume: (default-to u0 (get monthly-volume (map-get? market-conditions category)))
      })
      
      (ok true)
    )
  )
)

;; Create bulk purchase contract
(define-public (create-bulk-contract 
  (seller-address principal)
  (product-category (string-ascii 32))
  (quantity uint)
  (unit-price uint)
  (delivery-date uint)
  (payment-terms (string-ascii 32))
  (quality-requirements (string-ascii 64))
)
  (let (
    (contract-id (get-next-contract-id))
    (total-value (* quantity unit-price))
    (bulk-price (calculate-bulk-discount quantity unit-price u500)) ;; 5% bulk discount
  )
    (asserts! (>= quantity BULK-DISCOUNT-THRESHOLD) ERR-INVALID-PARAMS)
    (asserts! (> delivery-date burn-block-height) ERR-INVALID-PARAMS)
    (asserts! (var-get market-active) ERR-MARKET-CLOSED)
    
    (map-set bulk-contracts contract-id {
      buyer-address: tx-sender,
      seller-address: seller-address,
      product-category: product-category,
      quantity: quantity,
      unit-price: bulk-price,
      total-value: (* quantity bulk-price),
      delivery-date: delivery-date,
      contract-status: "pending",
      payment-terms: payment-terms,
      quality-requirements: quality-requirements,
      penalty-clause: (/ (* quantity bulk-price) u20), ;; 5% penalty
      created-at: burn-block-height
    })
    
    (ok contract-id)
  )
)

;; Accept bulk contract (by seller)
(define-public (accept-bulk-contract (contract-id uint))
  (let (
    (contract (map-get? bulk-contracts contract-id))
  )
    (asserts! (is-some contract) ERR-NOT-FOUND)
    
    (let (
      (contract-data (unwrap-panic contract))
    )
      (asserts! (is-eq tx-sender (get seller-address contract-data)) ERR-UNAUTHORIZED)
      (asserts! (is-eq (get contract-status contract-data) "pending") ERR-INVALID-PARAMS)
      
      (map-set bulk-contracts contract-id 
        (merge contract-data { contract-status: "active" })
      )
      
      (ok true)
    )
  )
)

;; Record price transaction for market analysis
(define-public (record-price-transaction 
  (category (string-ascii 32))
  (price uint)
  (volume uint)
  (source (string-ascii 16))
)
  (begin
    (asserts! (is-pricing-authorized tx-sender) ERR-UNAUTHORIZED)
    (asserts! (and (> price u0) (> volume u0)) ERR-INVALID-PARAMS)
    
    (map-set price-history 
      { category: category, timestamp: burn-block-height }
      {
        price: price,
        volume: volume,
        transaction-count: u1,
        market-maker: tx-sender,
        price-source: source
      }
    )
    
    (ok true)
  )
)

;; Set supplier pricing strategy
(define-public (set-pricing-strategy 
  (pricing-model (string-ascii 16))
  (min-margin uint)
  (volume-tiers (list 5 uint))
  (tier-discounts (list 5 uint))
  (auto-pricing bool)
)
  (begin
    (map-set supplier-strategies tx-sender {
      pricing-model: pricing-model,
      min-margin: min-margin,
      preferred-buyers: (list),
      volume-tiers: volume-tiers,
      tier-discounts: tier-discounts,
      payment-terms: "net-30",
      auto-pricing: auto-pricing
    })
    
    (ok true)
  )
)

;; Update revenue metrics
(define-public (update-revenue-metrics 
  (revenue uint)
  (cost uint)
  (transaction-count uint)
  (customer-satisfaction uint)
)
  (let (
    (existing-metrics (map-get? revenue-metrics tx-sender))
    (new-total-revenue (+ revenue (default-to u0 (get total-revenue (map-get? revenue-metrics tx-sender)))))
    (new-total-cost (+ cost (default-to u0 (get total-cost (map-get? revenue-metrics tx-sender)))))
  )
    (map-set revenue-metrics tx-sender {
      total-revenue: new-total-revenue,
      total-cost: new-total-cost,
      gross-margin: (if (> new-total-revenue u0) 
        (/ (* (- new-total-revenue new-total-cost) u100) new-total-revenue) 
        u0
      ),
      transaction-count: transaction-count,
      average-order-value: (if (> transaction-count u0) (/ new-total-revenue transaction-count) u0),
      customer-satisfaction: customer-satisfaction,
      retention-rate: u85, ;; Default retention rate
      last-updated: burn-block-height
    })
    
    (ok true)
  )
)

;; Authorize pricing operator
(define-public (authorize-pricing-operator (operator principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (map-set authorized-pricing-operators operator true)
    (ok true)
  )
)

;; Read-only Functions

;; Get optimal price for item based on market conditions
(define-read-only (get-optimal-price (category (string-ascii 32)) (quantity uint) (quality-grade uint))
  (match (map-get? market-conditions category)
    market-data
    (let (
      (base-price (get average-price market-data))
      (raw-factor (/ (* (get current-demand market-data) u100) (get current-supply market-data)))
      (bounded-factor (if (< raw-factor u50) u50 (if (> raw-factor u200) u200 raw-factor)))
      (demand-factor bounded-factor)
      (quality-premium (* base-price (/ quality-grade u1000)))
      (dynamic-price (calculate-dynamic-price base-price demand-factor u100 quality-premium))
      (bulk-price (calculate-bulk-discount quantity dynamic-price u500))
    )
      (ok bulk-price)
    )
    ERR-NOT-FOUND
  )
)

;; Get market conditions for category
(define-read-only (get-market-conditions (category (string-ascii 32)))
  (map-get? market-conditions category)
)

;; Get bulk contract details
(define-read-only (get-bulk-contract (contract-id uint))
  (map-get? bulk-contracts contract-id)
)

;; Get supplier pricing strategy
(define-read-only (get-pricing-strategy (supplier principal))
  (map-get? supplier-strategies supplier)
)

;; Get revenue metrics
(define-read-only (get-revenue-metrics (participant principal))
  (map-get? revenue-metrics participant)
)

;; Calculate price with market factors
(define-read-only (calculate-market-price (base-price uint) (category (string-ascii 32)))
  (match (map-get? market-conditions category)
    market-data
    (let (
      (volatility (get volatility-index market-data))
      (trend-multiplier (if (is-eq (get price-trend market-data) "rising") u105 
                          (if (is-eq (get price-trend market-data) "falling") u95 u100)))
      (volatility-adjustment (+ u100 (/ volatility u10)))
      (adjusted-price (* (* base-price trend-multiplier) volatility-adjustment))
    )
      (ok (/ adjusted-price u10000))
    )
    (ok base-price)
  )
)

