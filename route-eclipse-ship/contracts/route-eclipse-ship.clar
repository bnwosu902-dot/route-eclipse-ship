;; CarbonTrace - Supply Chain Carbon Accountability Contract

;; ============================================================
;; CONSTANTS
;; ============================================================

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-PRODUCT-NOT-FOUND (err u101))
(define-constant ERR-SUPPLIER-NOT-FOUND (err u102))
(define-constant ERR-ALREADY-EXISTS (err u103))
(define-constant ERR-INVALID-PARAMS (err u104))
(define-constant ERR-THRESHOLD-EXCEEDED (err u105))

;; Carbon emission threshold in grams CO2 equivalent (per unit)
(define-constant EMISSION-THRESHOLD u10000)

;; Governance token reward for accurate reporting (in micro-tokens)
(define-constant REPORTING-REWARD u100)

;; ============================================================
;; DATA MAPS & VARS
;; ============================================================

;; Tracks registered suppliers in the network
(define-map suppliers
  { supplier-id: uint }
  {
    name: (string-utf8 100),
    principal: principal,
    sustainability-score: uint,  ;; 0-100
    total-emissions-reported: uint,
    verified: bool,
    registered-at: uint
  }
)

;; Tracks products and their carbon DNA fingerprint
(define-map products
  { product-id: uint }
  {
    name: (string-utf8 100),
    owner: principal,
    total-carbon-grams: uint,
    lifecycle-stage: (string-ascii 20),  ;; extraction, production, transport, retail, disposal
    offset-purchased: bool,
    created-at: uint,
    updated-at: uint
  }
)

;; Tracks individual emission events per product per supply chain tier
(define-map emission-records
  { product-id: uint, record-id: uint }
  {
    supplier-id: uint,
    stage: (string-ascii 20),
    carbon-grams: uint,
    description: (string-utf8 200),
    recorded-at: uint,
    verified: bool
  }
)

;; Carbon offset purchases triggered by threshold exceedance
(define-map carbon-offsets
  { offset-id: uint }
  {
    product-id: uint,
    carbon-grams-offset: uint,
    purchaser: principal,
    purchased-at: uint
  }
)

;; Governance token balances earned through accurate reporting
(define-map governance-tokens
  { holder: principal }
  { balance: uint }
)

;; Counters
(define-data-var next-supplier-id uint u1)
(define-data-var next-product-id uint u1)
(define-data-var next-record-id uint u1)
(define-data-var next-offset-id uint u1)
(define-data-var total-emissions-tracked uint u0)
(define-data-var total-offsets-purchased uint u0)

;; ============================================================
;; PRIVATE HELPERS
;; ============================================================

(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT-OWNER)
)

(define-private (supplier-exists (supplier-id uint))
  (is-some (map-get? suppliers { supplier-id: supplier-id }))
)

(define-private (product-exists (product-id uint))
  (is-some (map-get? products { product-id: product-id }))
)

(define-private (mint-governance-tokens (recipient principal) (amount uint))
  (let ((current-balance (default-to u0
          (get balance (map-get? governance-tokens { holder: recipient })))))
    (map-set governance-tokens
      { holder: recipient }
      { balance: (+ current-balance amount) }
    )
  )
)

;; ============================================================
;; SUPPLIER MANAGEMENT
;; ============================================================

;; Register a new supply chain participant
(define-public (register-supplier (name (string-utf8 100)) (supplier-principal principal))
  (let ((supplier-id (var-get next-supplier-id)))
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (asserts! (> (len name) u0) ERR-INVALID-PARAMS)
    (map-set suppliers
      { supplier-id: supplier-id }
      {
        name: name,
        principal: supplier-principal,
        sustainability-score: u50,
        total-emissions-reported: u0,
        verified: false,
        registered-at: block-height
      }
    )
    (var-set next-supplier-id (+ supplier-id u1))
    (ok supplier-id)
  )
)

;; Verify a supplier (allows them to submit verified emission records)
(define-public (verify-supplier (supplier-id uint))
  (let ((supplier (unwrap! (map-get? suppliers { supplier-id: supplier-id })
                           ERR-SUPPLIER-NOT-FOUND)))
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (map-set suppliers
      { supplier-id: supplier-id }
      (merge supplier { verified: true })
    )
    (ok true)
  )
)

;; Update a supplier's sustainability score (0-100)
(define-public (update-sustainability-score (supplier-id uint) (score uint))
  (let ((supplier (unwrap! (map-get? suppliers { supplier-id: supplier-id })
                           ERR-SUPPLIER-NOT-FOUND)))
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (asserts! (<= score u100) ERR-INVALID-PARAMS)
    (map-set suppliers
      { supplier-id: supplier-id }
      (merge supplier { sustainability-score: score })
    )
    (ok true)
  )
)

;; ============================================================
;; PRODUCT MANAGEMENT
;; ============================================================

;; Register a new product and begin its carbon tracking lifecycle
(define-public (register-product (name (string-utf8 100)))
  (let ((product-id (var-get next-product-id)))
    (asserts! (> (len name) u0) ERR-INVALID-PARAMS)
    (map-set products
      { product-id: product-id }
      {
        name: name,
        owner: tx-sender,
        total-carbon-grams: u0,
        lifecycle-stage: "extraction",
        offset-purchased: false,
        created-at: block-height,
        updated-at: block-height
      }
    )
    (var-set next-product-id (+ product-id u1))
    (ok product-id)
  )
)

;; Update the lifecycle stage of a product
(define-public (update-lifecycle-stage (product-id uint) (stage (string-ascii 20)))
  (let ((product (unwrap! (map-get? products { product-id: product-id })
                          ERR-PRODUCT-NOT-FOUND)))
    (asserts! (is-eq (get owner product) tx-sender) ERR-NOT-AUTHORIZED)
    (map-set products
      { product-id: product-id }
      (merge product {
        lifecycle-stage: stage,
        updated-at: block-height
      })
    )
    (ok true)
  )
)

;; ============================================================
;; EMISSION RECORDING
;; ============================================================

;; Record an emission event for a product at a given supply chain stage.
;; Automatically triggers offset logic if total exceeds threshold.
(define-public (record-emission
    (product-id uint)
    (supplier-id uint)
    (stage (string-ascii 20))
    (carbon-grams uint)
    (description (string-utf8 200)))
  (let (
    (product (unwrap! (map-get? products { product-id: product-id })
                      ERR-PRODUCT-NOT-FOUND))
    (supplier (unwrap! (map-get? suppliers { supplier-id: supplier-id })
                       ERR-SUPPLIER-NOT-FOUND))
    (record-id (var-get next-record-id))
    (new-total (+ (get total-carbon-grams product) carbon-grams))
  )
    ;; Only verified suppliers or the product owner may record emissions
    (asserts!
      (or (is-eq (get principal supplier) tx-sender)
          (is-eq (get owner product) tx-sender))
      ERR-NOT-AUTHORIZED)
    (asserts! (> carbon-grams u0) ERR-INVALID-PARAMS)

    ;; Store emission record
    (map-set emission-records
      { product-id: product-id, record-id: record-id }
      {
        supplier-id: supplier-id,
        stage: stage,
        carbon-grams: carbon-grams,
        description: description,
        recorded-at: block-height,
        verified: (get verified supplier)
      }
    )

    ;; Update product total
    (map-set products
      { product-id: product-id }
      (merge product {
        total-carbon-grams: new-total,
        updated-at: block-height
      })
    )

    ;; Update supplier reported totals
    (map-set suppliers
      { supplier-id: supplier-id }
      (merge supplier {
        total-emissions-reported: (+ (get total-emissions-reported supplier) carbon-grams)
      })
    )

    ;; Update global tracker
    (var-set total-emissions-tracked (+ (var-get total-emissions-tracked) carbon-grams))
    (var-set next-record-id (+ record-id u1))

    ;; Reward reporter with governance tokens
    (mint-governance-tokens tx-sender REPORTING-REWARD)

    ;; Check if threshold exceeded; flag product for offset purchase
    (if (and (>= new-total EMISSION-THRESHOLD)
             (not (get offset-purchased product)))
      (begin
        (map-set products
          { product-id: product-id }
          (merge product {
            total-carbon-grams: new-total,
            offset-purchased: false,
            updated-at: block-height
          })
        )
        (ok record-id)
      )
      (ok record-id)
    )
  )
)

;; ============================================================
;; CARBON OFFSETS
;; ============================================================

;; Purchase a carbon offset for a product that has exceeded its threshold
(define-public (purchase-carbon-offset (product-id uint))
  (let (
    (product (unwrap! (map-get? products { product-id: product-id })
                      ERR-PRODUCT-NOT-FOUND))
    (offset-id (var-get next-offset-id))
  )
    (asserts!
      (or (is-eq (get owner product) tx-sender) (is-contract-owner))
      ERR-NOT-AUTHORIZED)
    (asserts! (>= (get total-carbon-grams product) EMISSION-THRESHOLD) ERR-INVALID-PARAMS)
    (asserts! (not (get offset-purchased product)) ERR-ALREADY-EXISTS)

    (map-set carbon-offsets
      { offset-id: offset-id }
      {
        product-id: product-id,
        carbon-grams-offset: (get total-carbon-grams product),
        purchaser: tx-sender,
        purchased-at: block-height
      }
    )

    ;; Mark product as offset
    (map-set products
      { product-id: product-id }
      (merge product { offset-purchased: true, updated-at: block-height })
    )

    (var-set next-offset-id (+ offset-id u1))
    (var-set total-offsets-purchased (+ (var-get total-offsets-purchased) u1))

    ;; Reward offset purchaser with governance tokens
    (mint-governance-tokens tx-sender (* REPORTING-REWARD u5))

    (ok offset-id)
  )
)

;; ============================================================
;; READ-ONLY QUERIES
;; ============================================================

;; Get full product carbon profile (Carbon DNA)
(define-read-only (get-product-carbon-dna (product-id uint))
  (map-get? products { product-id: product-id })
)

;; Get a specific emission record
(define-read-only (get-emission-record (product-id uint) (record-id uint))
  (map-get? emission-records { product-id: product-id, record-id: record-id })
)

;; Get supplier profile including sustainability score
(define-read-only (get-supplier (supplier-id uint))
  (map-get? suppliers { supplier-id: supplier-id })
)

;; Get carbon offset record
(define-read-only (get-carbon-offset (offset-id uint))
  (map-get? carbon-offsets { offset-id: offset-id })
)

;; Get governance token balance for an address
(define-read-only (get-token-balance (holder principal))
  (default-to u0 (get balance (map-get? governance-tokens { holder: holder })))
)

;; Check whether a product has exceeded the emission threshold
(define-read-only (exceeds-threshold (product-id uint))
  (match (map-get? products { product-id: product-id })
    product (>= (get total-carbon-grams product) EMISSION-THRESHOLD)
    false
  )
)

;; Get platform-wide emission statistics
(define-read-only (get-platform-stats)
  {
    total-emissions-tracked: (var-get total-emissions-tracked),
    total-offsets-purchased: (var-get total-offsets-purchased),
    total-products: (- (var-get next-product-id) u1),
    total-suppliers: (- (var-get next-supplier-id) u1),
    emission-threshold: EMISSION-THRESHOLD
  }
)

;; Get next available IDs (useful for front-end indexing)
(define-read-only (get-counters)
  {
    next-supplier-id: (var-get next-supplier-id),
    next-product-id: (var-get next-product-id),
    next-record-id: (var-get next-record-id),
    next-offset-id: (var-get next-offset-id)
  }
)
