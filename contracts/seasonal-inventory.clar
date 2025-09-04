;; Seasonal Inventory Planning Smart Contract
;; A retail demand forecasting system with trend analysis, supplier coordination, and markdown optimization

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-params (err u102))
(define-constant err-already-exists (err u103))
(define-constant min-stock-threshold u10)
(define-constant max-forecast-periods u12)

;; Data Variables
(define-data-var next-product-id uint u1)
(define-data-var next-supplier-id uint u1)
(define-data-var next-forecast-id uint u1)

;; Data Maps
(define-map products
  { product-id: uint }
  {
    name: (string-ascii 50),
    category: (string-ascii 30),
    current-stock: uint,
    reorder-level: uint,
    unit-cost: uint,
    selling-price: uint,
    seasonal-multiplier: uint, ;; 100 = 1.0x, 150 = 1.5x
    created-at: uint
  }
)

(define-map suppliers
  { supplier-id: uint }
  {
    name: (string-ascii 50),
    contact: (string-ascii 100),
    lead-time-days: uint,
    reliability-score: uint, ;; 1-100
    active: bool
  }
)

(define-map demand-forecasts
  { forecast-id: uint }
  {
    product-id: uint,
    period: uint, ;; months ahead
    predicted-demand: uint,
    confidence-level: uint, ;; 1-100
    trend-factor: uint, ;; 100 = stable, >100 = growing, <100 = declining
    created-at: uint
  }
)

(define-map product-suppliers
  { product-id: uint, supplier-id: uint }
  {
    is-primary: bool,
    cost-per-unit: uint,
    min-order-quantity: uint
  }
)

(define-map markdown-schedules
  { product-id: uint }
  {
    markdown-percentage: uint, ;; 10 = 10% off
    start-period: uint,
    end-period: uint,
    reason: (string-ascii 50)
  }
)

;; Public Functions

;; Add a new product to the inventory system
(define-public (add-product 
    (name (string-ascii 50))
    (category (string-ascii 30))
    (current-stock uint)
    (reorder-level uint)
    (unit-cost uint)
    (selling-price uint)
    (seasonal-multiplier uint)
  )
  (let ((product-id (var-get next-product-id)))
    (asserts! (> (len name) u0) err-invalid-params)
    (asserts! (> selling-price unit-cost) err-invalid-params)
    (asserts! (>= seasonal-multiplier u50) err-invalid-params) ;; minimum 0.5x multiplier
    
    (map-set products
      { product-id: product-id }
      {
        name: name,
        category: category,
        current-stock: current-stock,
        reorder-level: reorder-level,
        unit-cost: unit-cost,
        selling-price: selling-price,
        seasonal-multiplier: seasonal-multiplier,
        created-at: stacks-block-height
      }
    )
    
    (var-set next-product-id (+ product-id u1))
    (ok product-id)
  )
)

;; Add a new supplier
(define-public (add-supplier
    (name (string-ascii 50))
    (contact (string-ascii 100))
    (lead-time-days uint)
    (reliability-score uint)
  )
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> (len name) u0) err-invalid-params)
    (asserts! (<= reliability-score u100) err-invalid-params)
    
    (let ((supplier-id (var-get next-supplier-id)))
      (map-set suppliers
        { supplier-id: supplier-id }
        {
          name: name,
          contact: contact,
          lead-time-days: lead-time-days,
          reliability-score: reliability-score,
          active: true
        }
      )
      
      (var-set next-supplier-id (+ supplier-id u1))
      (ok supplier-id)
    )
  )
)

;; Create demand forecast
(define-public (create-demand-forecast
    (product-id uint)
    (period uint)
    (predicted-demand uint)
    (confidence-level uint)
    (trend-factor uint)
  )
  (begin
    (asserts! (is-some (map-get? products { product-id: product-id })) err-not-found)
    (asserts! (<= period max-forecast-periods) err-invalid-params)
    (asserts! (<= confidence-level u100) err-invalid-params)
    
    (let ((forecast-id (var-get next-forecast-id)))
      (map-set demand-forecasts
        { forecast-id: forecast-id }
        {
          product-id: product-id,
          period: period,
          predicted-demand: predicted-demand,
          confidence-level: confidence-level,
          trend-factor: trend-factor,
          created-at: stacks-block-height
        }
      )
      
      (var-set next-forecast-id (+ forecast-id u1))
      (ok forecast-id)
    )
  )
)

;; Link product to supplier
(define-public (link-product-supplier
    (product-id uint)
    (supplier-id uint)
    (is-primary bool)
    (cost-per-unit uint)
    (min-order-quantity uint)
  )
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-some (map-get? products { product-id: product-id })) err-not-found)
    (asserts! (is-some (map-get? suppliers { supplier-id: supplier-id })) err-not-found)
    
    (map-set product-suppliers
      { product-id: product-id, supplier-id: supplier-id }
      {
        is-primary: is-primary,
        cost-per-unit: cost-per-unit,
        min-order-quantity: min-order-quantity
      }
    )
    (ok true)
  )
)

;; Schedule markdown for seasonal optimization
(define-public (schedule-markdown
    (product-id uint)
    (markdown-percentage uint)
    (start-period uint)
    (end-period uint)
    (reason (string-ascii 50))
  )
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-some (map-get? products { product-id: product-id })) err-not-found)
    (asserts! (<= markdown-percentage u70) err-invalid-params) ;; max 70% off
    (asserts! (< start-period end-period) err-invalid-params)
    
    (map-set markdown-schedules
      { product-id: product-id }
      {
        markdown-percentage: markdown-percentage,
        start-period: start-period,
        end-period: end-period,
        reason: reason
      }
    )
    (ok true)
  )
)

;; Update stock levels
(define-public (update-stock
    (product-id uint)
    (new-stock-level uint)
  )
  (let ((product (unwrap! (map-get? products { product-id: product-id }) err-not-found)))
    (map-set products
      { product-id: product-id }
      (merge product { current-stock: new-stock-level })
    )
    (ok true)
  )
)

;; Read-only Functions

;; Get product information
(define-read-only (get-product (product-id uint))
  (map-get? products { product-id: product-id })
)

;; Get supplier information
(define-read-only (get-supplier (supplier-id uint))
  (map-get? suppliers { supplier-id: supplier-id })
)

;; Get demand forecast
(define-read-only (get-demand-forecast (forecast-id uint))
  (map-get? demand-forecasts { forecast-id: forecast-id })
)

;; Get product-supplier relationship
(define-read-only (get-product-supplier (product-id uint) (supplier-id uint))
  (map-get? product-suppliers { product-id: product-id, supplier-id: supplier-id })
)

;; Get markdown schedule
(define-read-only (get-markdown-schedule (product-id uint))
  (map-get? markdown-schedules { product-id: product-id })
)

;; Check if product needs reordering
(define-read-only (needs-reorder (product-id uint))
  (match (map-get? products { product-id: product-id })
    product (<= (get current-stock product) (get reorder-level product))
    false
  )
)

;; Calculate adjusted demand based on seasonal multiplier
(define-read-only (calculate-seasonal-demand (product-id uint) (base-demand uint))
  (match (map-get? products { product-id: product-id })
    product (/ (* base-demand (get seasonal-multiplier product)) u100)
    u0
  )
)

;; Calculate optimized price with markdown
(define-read-only (calculate-markdown-price (product-id uint))
  (let (
    (product (unwrap! (map-get? products { product-id: product-id }) (some u0)))
    (markdown (map-get? markdown-schedules { product-id: product-id }))
  )
    (match markdown
      schedule (
        let (
          (original-price (get selling-price product))
          (discount (get markdown-percentage schedule))
        )
        (some (- original-price (/ (* original-price discount) u100)))
      )
      (some (get selling-price product))
    )
  )
)

;; Get total products count
(define-read-only (get-total-products)
  (- (var-get next-product-id) u1)
)

;; Get total suppliers count
(define-read-only (get-total-suppliers)
  (- (var-get next-supplier-id) u1)
)

;; Get total forecasts count
(define-read-only (get-total-forecasts)
  (- (var-get next-forecast-id) u1)
)
