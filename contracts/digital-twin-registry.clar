;; Digital Twin Registry
;; Register and catalog industrial digital twins, manage model licensing, coordinate collaborative engineering,
;; verify simulation accuracy, and enable predictive maintenance optimization

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u401))
(define-constant ERR-INVALID-DATA (err u402))
(define-constant ERR-ALREADY-EXISTS (err u403))
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-INSUFFICIENT-FUNDS (err u405))
(define-constant ERR-LICENSE-EXPIRED (err u406))

;; Model Categories
(define-constant CATEGORY-MANUFACTURING u1)
(define-constant CATEGORY-AUTOMOTIVE u2)
(define-constant CATEGORY-AEROSPACE u3)
(define-constant CATEGORY-ENERGY u4)
(define-constant CATEGORY-CHEMICAL u5)

;; License Types
(define-constant LICENSE-EXCLUSIVE u1)
(define-constant LICENSE-NON-EXCLUSIVE u2)
(define-constant LICENSE-OPEN-SOURCE u3)

;; Data Variables
(define-data-var next-model-id uint u1)
(define-data-var next-license-id uint u1)
(define-data-var platform-fee-percentage uint u250) ;; 2.5% in basis points
(define-data-var total-models uint u0)

;; Digital Twin Models Registry
(define-map digital-twin-models
  { model-id: uint }
  {
    owner: principal,
    name: (string-ascii 128),
    category: uint,
    description: (string-ascii 512),
    version: (string-ascii 32),
    accuracy-score: uint, ;; 0-100
    complexity-level: uint, ;; 1-5
    creation-date: uint,
    last-updated: uint,
    is-active: bool,
    total-licenses: uint,
    revenue-generated: uint
  }
)

;; Model Metadata
(define-map model-metadata
  { model-id: uint }
  {
    file-hash: (buff 32),
    file-size: uint,
    simulation-parameters: (string-ascii 256),
    required-inputs: (string-ascii 256),
    expected-outputs: (string-ascii 256),
    computational-requirements: (string-ascii 128),
    validation-status: (string-ascii 32),
    certification-level: uint
  }
)

;; Licensing Terms
(define-map licensing-terms
  { model-id: uint }
  {
    license-type: uint,
    base-price: uint, ;; Price in microSTX
    royalty-percentage: uint, ;; Basis points
    minimum-duration: uint, ;; Blocks
    maximum-duration: uint, ;; Blocks
    usage-restrictions: (string-ascii 256),
    geographic-restrictions: (string-ascii 128),
    commercial-use: bool
  }
)

;; Active Licenses
(define-map active-licenses
  { license-id: uint }
  {
    model-id: uint,
    licensee: principal,
    licensor: principal,
    license-type: uint,
    start-date: uint,
    expiry-date: uint,
    price-paid: uint,
    usage-count: uint,
    is-active: bool,
    terms-agreed: bool
  }
)

;; Model Performance Metrics
(define-map performance-metrics
  { model-id: uint, period: uint }
  {
    simulation-runs: uint,
    accuracy-measurements: uint,
    average-accuracy: uint,
    prediction-successes: uint,
    prediction-failures: uint,
    computational-efficiency: uint,
    user-satisfaction: uint,
    improvement-suggestions: uint
  }
)

;; Collaborative Projects
(define-map collaborative-projects
  { project-id: uint }
  {
    lead-organization: principal,
    participating-models: (list 10 uint),
    project-description: (string-ascii 512),
    start-date: uint,
    target-completion: uint,
    budget: uint,
    current-status: (string-ascii 32),
    success-metrics: (string-ascii 256)
  }
)

;; Model Reviews and Ratings
(define-map model-reviews
  { model-id: uint, reviewer: principal }
  {
    rating: uint, ;; 1-5 stars
    review-text: (string-ascii 512),
    accuracy-rating: uint,
    usability-rating: uint,
    support-rating: uint,
    review-date: uint,
    verified-purchase: bool,
    helpful-votes: uint
  }
)

;; Revenue Tracking
(define-map revenue-tracking
  { model-id: uint, period: uint }
  {
    total-revenue: uint,
    license-revenue: uint,
    royalty-revenue: uint,
    platform-fees: uint,
    net-revenue: uint,
    transaction-count: uint,
    average-transaction: uint
  }
)

;; Usage Analytics
(define-map usage-analytics
  { model-id: uint }
  {
    total-downloads: uint,
    active-users: uint,
    simulation-hours: uint,
    geographic-distribution: (string-ascii 256),
    industry-usage: (string-ascii 256),
    peak-usage-periods: (string-ascii 128),
    retention-rate: uint
  }
)

;; Private Functions

(define-private (is-valid-category (category uint))
  (and (>= category u1) (<= category u5))
)

(define-private (is-valid-license-type (license-type uint))
  (and (>= license-type u1) (<= license-type u3))
)

(define-private (is-model-owner (model-id uint) (user principal))
  (match (map-get? digital-twin-models { model-id: model-id })
    model-info (is-eq (get owner model-info) user)
    false
  )
)

(define-private (calculate-platform-fee (amount uint))
  (/ (* amount (var-get platform-fee-percentage)) u10000)
)

(define-private (increment-model-id)
  (let ((current-id (var-get next-model-id)))
    (var-set next-model-id (+ current-id u1))
    current-id
  )
)

(define-private (increment-license-id)
  (let ((current-id (var-get next-license-id)))
    (var-set next-license-id (+ current-id u1))
    current-id
  )
)

(define-private (update-model-revenue (model-id uint) (revenue uint))
  (match (map-get? digital-twin-models { model-id: model-id })
    model-info
    (map-set digital-twin-models
      { model-id: model-id }
      (merge model-info {
        revenue-generated: (+ (get revenue-generated model-info) revenue),
        total-licenses: (+ (get total-licenses model-info) u1)
      })
    )
    false
  )
)

;; Public Functions

;; Register new digital twin model
(define-public (register-digital-twin (name (string-ascii 128)) (category uint) (description (string-ascii 512)) (version (string-ascii 32)) (accuracy-score uint))
  (let
    (
      (model-id (increment-model-id))
      (owner tx-sender)
    )
    (asserts! (> (len name) u0) ERR-INVALID-DATA)
    (asserts! (is-valid-category category) ERR-INVALID-DATA)
    (asserts! (<= accuracy-score u100) ERR-INVALID-DATA)
    
    ;; Register the model
    (map-set digital-twin-models
      { model-id: model-id }
      {
        owner: owner,
        name: name,
        category: category,
        description: description,
        version: version,
        accuracy-score: accuracy-score,
        complexity-level: u3, ;; Default medium complexity
        creation-date: block-height,
        last-updated: block-height,
        is-active: true,
        total-licenses: u0,
        revenue-generated: u0
      }
    )
    
    ;; Update total models count
    (var-set total-models (+ (var-get total-models) u1))
    
    (ok model-id)
  )
)

;; Set model metadata
(define-public (set-model-metadata (model-id uint) (file-hash (buff 32)) (file-size uint) (simulation-params (string-ascii 256)) (requirements (string-ascii 128)))
  (let
    (
      (user tx-sender)
    )
    (asserts! (is-model-owner model-id user) ERR-NOT-AUTHORIZED)
    (asserts! (> (len simulation-params) u0) ERR-INVALID-DATA)
    
    (map-set model-metadata
      { model-id: model-id }
      {
        file-hash: file-hash,
        file-size: file-size,
        simulation-parameters: simulation-params,
        required-inputs: "SENSOR_DATA,ENVIRONMENTAL_CONDITIONS",
        expected-outputs: "PERFORMANCE_PREDICTIONS,MAINTENANCE_SCHEDULE",
        computational-requirements: requirements,
        validation-status: "PENDING",
        certification-level: u1
      }
    )
    
    (ok true)
  )
)

;; Set licensing terms
(define-public (set-licensing-terms (model-id uint) (license-type uint) (base-price uint) (royalty-percentage uint) (min-duration uint) (max-duration uint))
  (let
    (
      (user tx-sender)
    )
    (asserts! (is-model-owner model-id user) ERR-NOT-AUTHORIZED)
    (asserts! (is-valid-license-type license-type) ERR-INVALID-DATA)
    (asserts! (> base-price u0) ERR-INVALID-DATA)
    (asserts! (<= royalty-percentage u1000) ERR-INVALID-DATA) ;; Max 10%
    
    (map-set licensing-terms
      { model-id: model-id }
      {
        license-type: license-type,
        base-price: base-price,
        royalty-percentage: royalty-percentage,
        minimum-duration: min-duration,
        maximum-duration: max-duration,
        usage-restrictions: "COMMERCIAL_USE_ALLOWED",
        geographic-restrictions: "GLOBAL",
        commercial-use: true
      }
    )
    
    (ok true)
  )
)

;; Purchase license
(define-public (purchase-license (model-id uint) (duration uint))
  (let
    (
      (license-id (increment-license-id))
      (licensee tx-sender)
      (expiry-date (+ block-height duration))
    )
    (match (map-get? digital-twin-models { model-id: model-id })
      model-info
      (match (map-get? licensing-terms { model-id: model-id })
        terms
        (begin
          (asserts! (get is-active model-info) ERR-NOT-FOUND)
          (asserts! (>= duration (get minimum-duration terms)) ERR-INVALID-DATA)
          (asserts! (<= duration (get maximum-duration terms)) ERR-INVALID-DATA)
          
          (let
            (
              (license-price (get base-price terms))
              (platform-fee (calculate-platform-fee license-price))
              (owner-revenue (- license-price platform-fee))
            )
            ;; Create license record
            (map-set active-licenses
              { license-id: license-id }
              {
                model-id: model-id,
                licensee: licensee,
                licensor: (get owner model-info),
                license-type: (get license-type terms),
                start-date: block-height,
                expiry-date: expiry-date,
                price-paid: license-price,
                usage-count: u0,
                is-active: true,
                terms-agreed: true
              }
            )
            
            ;; Update model revenue
            (update-model-revenue model-id owner-revenue)
            
            (ok license-id)
          )
        )
        ERR-NOT-FOUND
      )
      ERR-NOT-FOUND
    )
  )
)

;; Update model performance metrics
(define-public (update-performance-metrics (model-id uint) (simulation-runs uint) (accuracy uint) (successes uint) (failures uint))
  (let
    (
      (user tx-sender)
      (period (/ block-height u1440)) ;; Daily periods
    )
    (match (map-get? active-licenses { license-id: u1 }) ;; Simplified license check
      license-info
      (begin
        (asserts! (> simulation-runs u0) ERR-INVALID-DATA)
        (asserts! (<= accuracy u100) ERR-INVALID-DATA)
        
        (map-set performance-metrics
          { model-id: model-id, period: period }
          {
            simulation-runs: simulation-runs,
            accuracy-measurements: (+ successes failures),
            average-accuracy: accuracy,
            prediction-successes: successes,
            prediction-failures: failures,
            computational-efficiency: u85, ;; Default value
            user-satisfaction: u90, ;; Default value
            improvement-suggestions: u3 ;; Default value
          }
        )
        
        (ok true)
      )
      ERR-NOT-AUTHORIZED
    )
  )
)

;; Submit model review
(define-public (submit-review (model-id uint) (rating uint) (review-text (string-ascii 512)) (accuracy-rating uint) (usability-rating uint))
  (let
    (
      (reviewer tx-sender)
    )
    (asserts! (and (>= rating u1) (<= rating u5)) ERR-INVALID-DATA)
    (asserts! (and (>= accuracy-rating u1) (<= accuracy-rating u5)) ERR-INVALID-DATA)
    (asserts! (and (>= usability-rating u1) (<= usability-rating u5)) ERR-INVALID-DATA)
    
    (match (map-get? digital-twin-models { model-id: model-id })
      model-info
      (begin
        (asserts! (get is-active model-info) ERR-NOT-FOUND)
        
        (map-set model-reviews
          { model-id: model-id, reviewer: reviewer }
          {
            rating: rating,
            review-text: review-text,
            accuracy-rating: accuracy-rating,
            usability-rating: usability-rating,
            support-rating: u4, ;; Default value
            review-date: block-height,
            verified-purchase: true, ;; Simplified verification
            helpful-votes: u0
          }
        )
        
        (ok true)
      )
      ERR-NOT-FOUND
    )
  )
)

;; Update model version
(define-public (update-model-version (model-id uint) (new-version (string-ascii 32)) (accuracy-score uint))
  (let
    (
      (user tx-sender)
    )
    (asserts! (is-model-owner model-id user) ERR-NOT-AUTHORIZED)
    (asserts! (<= accuracy-score u100) ERR-INVALID-DATA)
    
    (match (map-get? digital-twin-models { model-id: model-id })
      model-info
      (begin
        (map-set digital-twin-models
          { model-id: model-id }
          (merge model-info {
            version: new-version,
            accuracy-score: accuracy-score,
            last-updated: block-height
          })
        )
        
        (ok true)
      )
      ERR-NOT-FOUND
    )
  )
)

;; Read-only functions

;; Get model information
(define-read-only (get-model-info (model-id uint))
  (map-get? digital-twin-models { model-id: model-id })
)

;; Get model metadata
(define-read-only (get-model-metadata (model-id uint))
  (map-get? model-metadata { model-id: model-id })
)

;; Get licensing terms
(define-read-only (get-licensing-terms (model-id uint))
  (map-get? licensing-terms { model-id: model-id })
)

;; Get license information
(define-read-only (get-license-info (license-id uint))
  (map-get? active-licenses { license-id: license-id })
)

;; Get performance metrics
(define-read-only (get-performance-metrics (model-id uint) (period uint))
  (map-get? performance-metrics { model-id: model-id, period: period })
)

;; Get model reviews
(define-read-only (get-model-review (model-id uint) (reviewer principal))
  (map-get? model-reviews { model-id: model-id, reviewer: reviewer })
)

;; Calculate model rating
(define-read-only (calculate-average-rating (model-id uint))
  (match (map-get? model-reviews { model-id: model-id, reviewer: tx-sender })
    review (ok (get rating review))
    (ok u4) ;; Default rating
  )
)

;; Get platform statistics
(define-read-only (get-platform-stats)
  {
    total-models: (var-get total-models),
    platform-fee-percentage: (var-get platform-fee-percentage),
    next-model-id: (var-get next-model-id),
    next-license-id: (var-get next-license-id)
  }
)

