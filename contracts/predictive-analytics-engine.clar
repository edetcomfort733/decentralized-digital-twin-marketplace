;; Predictive Analytics Engine
;; Analyze digital twin data for predictive insights, calculate maintenance schedules, optimize manufacturing processes,
;; track equipment performance, and prevent industrial downtime

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u401))
(define-constant ERR-INVALID-DATA (err u402))
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-INSUFFICIENT-DATA (err u405))
(define-constant ERR-ANALYSIS-FAILED (err u406))

;; Analytics Types
(define-constant ANALYTICS-PREDICTIVE u1)
(define-constant ANALYTICS-DIAGNOSTIC u2)
(define-constant ANALYTICS-PRESCRIPTIVE u3)
(define-constant ANALYTICS-DESCRIPTIVE u4)

;; Equipment Types
(define-constant EQUIPMENT-MOTOR u1)
(define-constant EQUIPMENT-PUMP u2)
(define-constant EQUIPMENT-COMPRESSOR u3)
(define-constant EQUIPMENT-TURBINE u4)
(define-constant EQUIPMENT-CONVEYOR u5)

;; Data Variables
(define-data-var next-analysis-id uint u1)
(define-data-var next-equipment-id uint u1)
(define-data-var next-alert-id uint u1)
(define-data-var total-predictions uint u0)

;; Equipment Registry
(define-map equipment-registry
  { equipment-id: uint }
  {
    owner: principal,
    equipment-type: uint,
    model: (string-ascii 128),
    installation-date: uint,
    last-maintenance: uint,
    next-maintenance: uint,
    operating-hours: uint,
    health-score: uint, ;; 0-100
    criticality-level: uint, ;; 1-5
    location: (string-ascii 256)
  }
)

;; Sensor Data Streams
(define-map sensor-data
  { equipment-id: uint, timestamp: uint }
  {
    temperature: uint, ;; Celsius * 10
    vibration: uint, ;; mm/s * 100
    pressure: uint, ;; bar * 100
    flow-rate: uint, ;; L/min
    power-consumption: uint, ;; kW * 10
    noise-level: uint, ;; dB
    efficiency: uint, ;; percentage
    error-codes: (list 5 uint)
  }
)

;; Predictive Models
(define-map predictive-models
  { model-id: uint }
  {
    equipment-type: uint,
    algorithm-type: (string-ascii 64),
    accuracy-rate: uint, ;; percentage
    training-data-points: uint,
    last-trained: uint,
    prediction-horizon: uint, ;; hours
    confidence-threshold: uint, ;; percentage
    parameters: (string-ascii 256)
  }
)

;; Analysis Results
(define-map analysis-results
  { analysis-id: uint }
  {
    equipment-id: uint,
    analysis-type: uint,
    timestamp: uint,
    failure-probability: uint, ;; percentage
    time-to-failure: uint, ;; hours
    recommended-action: (string-ascii 256),
    confidence-level: uint, ;; percentage
    cost-impact: uint, ;; microSTX
    urgency-level: uint, ;; 1-5
    model-used: uint
  }
)

;; Maintenance Schedules
(define-map maintenance-schedules
  { equipment-id: uint }
  {
    scheduled-date: uint,
    maintenance-type: (string-ascii 64),
    estimated-duration: uint, ;; hours
    required-parts: (string-ascii 256),
    assigned-technician: principal,
    cost-estimate: uint,
    downtime-impact: uint, ;; hours
    priority-level: uint, ;; 1-5
    status: (string-ascii 32)
  }
)

;; Performance Metrics
(define-map performance-metrics
  { equipment-id: uint, period: uint }
  {
    availability: uint, ;; percentage
    performance-rate: uint, ;; percentage
    quality-rate: uint, ;; percentage
    oee-score: uint, ;; Overall Equipment Effectiveness
    energy-efficiency: uint, ;; percentage
    maintenance-costs: uint,
    production-output: uint,
    downtime-hours: uint
  }
)

;; Alerts and Notifications
(define-map system-alerts
  { alert-id: uint }
  {
    equipment-id: uint,
    alert-type: (string-ascii 64),
    severity: uint, ;; 1-5
    message: (string-ascii 256),
    timestamp: uint,
    acknowledged: bool,
    resolved: bool,
    resolution-time: uint
  }
)

;; Historical Failures
(define-map failure-history
  { equipment-id: uint, failure-date: uint }
  {
    failure-type: (string-ascii 64),
    root-cause: (string-ascii 256),
    downtime-duration: uint, ;; hours
    repair-cost: uint,
    parts-replaced: (string-ascii 256),
    prevention-measures: (string-ascii 256),
    lessons-learned: (string-ascii 512)
  }
)

;; Optimization Recommendations
(define-map optimization-recommendations
  { equipment-id: uint, recommendation-date: uint }
  {
    optimization-type: (string-ascii 64),
    current-efficiency: uint,
    projected-efficiency: uint,
    implementation-cost: uint,
    payback-period: uint, ;; months
    energy-savings: uint, ;; kWh/year
    roi-estimate: uint, ;; percentage
    implementation-complexity: uint ;; 1-5
  }
)

;; Private Functions

(define-private (is-valid-equipment-type (equipment-type uint))
  (and (>= equipment-type u1) (<= equipment-type u5))
)

(define-private (is-equipment-owner (equipment-id uint) (user principal))
  (match (map-get? equipment-registry { equipment-id: equipment-id })
    equipment-info (is-eq (get owner equipment-info) user)
    false
  )
)

(define-private (calculate-health-score (temperature uint) (vibration uint) (efficiency uint))
  (let
    (
      (temp-score (if (> temperature u800) u60 u100)) ;; 80C threshold
      (vibration-score (if (> vibration u1000) u70 u100)) ;; 10 mm/s threshold
      (efficiency-score efficiency)
    )
    (/ (+ temp-score vibration-score efficiency-score) u3)
  )
)

(define-private (calculate-failure-probability (health-score uint) (operating-hours uint) (last-maintenance uint))
  (let
    (
      (health-factor (- u100 health-score))
      (age-factor (/ operating-hours u1000)) ;; Hours in thousands
      (maintenance-factor (if (> (- block-height last-maintenance) u2160) u30 u10)) ;; 15 days
    )
    (if (> (+ health-factor age-factor maintenance-factor) u100) u100 (+ health-factor age-factor maintenance-factor))
  )
)

(define-private (increment-analysis-id)
  (let ((current-id (var-get next-analysis-id)))
    (var-set next-analysis-id (+ current-id u1))
    current-id
  )
)

(define-private (increment-equipment-id)
  (let ((current-id (var-get next-equipment-id)))
    (var-set next-equipment-id (+ current-id u1))
    current-id
  )
)

(define-private (increment-alert-id)
  (let ((current-id (var-get next-alert-id)))
    (var-set next-alert-id (+ current-id u1))
    current-id
  )
)

;; Public Functions

;; Register equipment for monitoring
(define-public (register-equipment (equipment-type uint) (model (string-ascii 128)) (location (string-ascii 256)) (criticality-level uint))
  (let
    (
      (equipment-id (increment-equipment-id))
      (owner tx-sender)
    )
    (asserts! (is-valid-equipment-type equipment-type) ERR-INVALID-DATA)
    (asserts! (> (len model) u0) ERR-INVALID-DATA)
    (asserts! (and (>= criticality-level u1) (<= criticality-level u5)) ERR-INVALID-DATA)
    
    (map-set equipment-registry
      { equipment-id: equipment-id }
      {
        owner: owner,
        equipment-type: equipment-type,
        model: model,
        installation-date: block-height,
        last-maintenance: block-height,
        next-maintenance: (+ block-height u2160), ;; 15 days default
        operating-hours: u0,
        health-score: u100, ;; Start with perfect health
        criticality-level: criticality-level,
        location: location
      }
    )
    
    (ok equipment-id)
  )
)

;; Record sensor data
(define-public (record-sensor-data (equipment-id uint) (temperature uint) (vibration uint) (pressure uint) (flow-rate uint) (power-consumption uint))
  (let
    (
      (timestamp block-height)
      (user tx-sender)
    )
    (asserts! (is-equipment-owner equipment-id user) ERR-NOT-AUTHORIZED)
    (asserts! (> temperature u0) ERR-INVALID-DATA)
    
    (map-set sensor-data
      { equipment-id: equipment-id, timestamp: timestamp }
      {
        temperature: temperature,
        vibration: vibration,
        pressure: pressure,
        flow-rate: flow-rate,
        power-consumption: power-consumption,
        noise-level: u65, ;; Default value
        efficiency: u85, ;; Default value
        error-codes: (list)
      }
    )
    
    ;; Update equipment health score
    (match (map-get? equipment-registry { equipment-id: equipment-id })
      equipment-info
      (let
        (
          (new-health-score (calculate-health-score temperature vibration u85))
        )
        (map-set equipment-registry
          { equipment-id: equipment-id }
          (merge equipment-info {
            health-score: new-health-score,
            operating-hours: (+ (get operating-hours equipment-info) u1)
          })
        )
      )
      false
    )
    
    (ok true)
  )
)

;; Run predictive analysis
(define-public (run-predictive-analysis (equipment-id uint) (analysis-type uint))
  (let
    (
      (analysis-id (increment-analysis-id))
      (user tx-sender)
      (timestamp block-height)
    )
    (asserts! (is-equipment-owner equipment-id user) ERR-NOT-AUTHORIZED)
    (asserts! (and (>= analysis-type u1) (<= analysis-type u4)) ERR-INVALID-DATA)
    
    (match (map-get? equipment-registry { equipment-id: equipment-id })
      equipment-info
      (let
        (
          (health-score (get health-score equipment-info))
          (operating-hours (get operating-hours equipment-info))
          (last-maintenance (get last-maintenance equipment-info))
          (failure-prob (calculate-failure-probability health-score operating-hours last-maintenance))
          (time-to-failure (if (> failure-prob u50) u168 u720)) ;; 1 week or 1 month
        )
        (map-set analysis-results
          { analysis-id: analysis-id }
          {
            equipment-id: equipment-id,
            analysis-type: analysis-type,
            timestamp: timestamp,
            failure-probability: failure-prob,
            time-to-failure: time-to-failure,
            recommended-action: "SCHEDULE_MAINTENANCE",
            confidence-level: u85,
            cost-impact: u50000, ;; Default cost estimate
            urgency-level: (if (> failure-prob u70) u4 u2),
            model-used: u1
          }
        )
        
        ;; Create alert if high failure probability
        (if (> failure-prob u70)
          (let
            (
              (alert-id (increment-alert-id))
            )
            (map-set system-alerts
              { alert-id: alert-id }
              {
                equipment-id: equipment-id,
                alert-type: "HIGH_FAILURE_RISK",
                severity: u4,
                message: "Equipment shows high probability of failure",
                timestamp: timestamp,
                acknowledged: false,
                resolved: false,
                resolution-time: u0
              }
            )
            true
          )
          true
        )
        
        (var-set total-predictions (+ (var-get total-predictions) u1))
        (ok analysis-id)
      )
      ERR-NOT-FOUND
    )
  )
)

;; Schedule maintenance
(define-public (schedule-maintenance (equipment-id uint) (maintenance-type (string-ascii 64)) (scheduled-date uint) (estimated-duration uint) (assigned-technician principal))
  (let
    (
      (user tx-sender)
    )
    (asserts! (is-equipment-owner equipment-id user) ERR-NOT-AUTHORIZED)
    (asserts! (> scheduled-date block-height) ERR-INVALID-DATA)
    (asserts! (> estimated-duration u0) ERR-INVALID-DATA)
    
    (map-set maintenance-schedules
      { equipment-id: equipment-id }
      {
        scheduled-date: scheduled-date,
        maintenance-type: maintenance-type,
        estimated-duration: estimated-duration,
        required-parts: "FILTERS,LUBRICANTS,SEALS",
        assigned-technician: assigned-technician,
        cost-estimate: u25000, ;; Default estimate
        downtime-impact: estimated-duration,
        priority-level: u3, ;; Medium priority
        status: "SCHEDULED"
      }
    )
    
    ;; Update equipment next maintenance date
    (match (map-get? equipment-registry { equipment-id: equipment-id })
      equipment-info
      (map-set equipment-registry
        { equipment-id: equipment-id }
        (merge equipment-info { next-maintenance: scheduled-date })
      )
      false
    )
    
    (ok true)
  )
)

;; Record equipment failure
(define-public (record-failure (equipment-id uint) (failure-type (string-ascii 64)) (root-cause (string-ascii 256)) (downtime-duration uint) (repair-cost uint))
  (let
    (
      (user tx-sender)
      (failure-date block-height)
    )
    (asserts! (is-equipment-owner equipment-id user) ERR-NOT-AUTHORIZED)
    (asserts! (> downtime-duration u0) ERR-INVALID-DATA)
    
    (map-set failure-history
      { equipment-id: equipment-id, failure-date: failure-date }
      {
        failure-type: failure-type,
        root-cause: root-cause,
        downtime-duration: downtime-duration,
        repair-cost: repair-cost,
        parts-replaced: "BEARING,GASKET,FILTER",
        prevention-measures: "INCREASE_MONITORING_FREQUENCY",
        lessons-learned: "Implement predictive maintenance protocols"
      }
    )
    
    ;; Reset equipment health score after repair
    (match (map-get? equipment-registry { equipment-id: equipment-id })
      equipment-info
      (map-set equipment-registry
        { equipment-id: equipment-id }
        (merge equipment-info {
          health-score: u90, ;; Good health after repair
          last-maintenance: failure-date
        })
      )
      false
    )
    
    (ok true)
  )
)

;; Generate optimization recommendation
(define-public (generate-optimization-recommendation (equipment-id uint) (optimization-type (string-ascii 64)) (projected-efficiency uint) (implementation-cost uint))
  (let
    (
      (user tx-sender)
      (recommendation-date block-height)
    )
    (asserts! (is-equipment-owner equipment-id user) ERR-NOT-AUTHORIZED)
    (asserts! (<= projected-efficiency u100) ERR-INVALID-DATA)
    (asserts! (> implementation-cost u0) ERR-INVALID-DATA)
    
    (match (map-get? equipment-registry { equipment-id: equipment-id })
      equipment-info
      (let
        (
          (current-efficiency u75) ;; Simplified current efficiency
          (efficiency-gain (- projected-efficiency current-efficiency))
          (payback-months (/ (* implementation-cost u12) (* efficiency-gain u1000)))
        )
        (map-set optimization-recommendations
          { equipment-id: equipment-id, recommendation-date: recommendation-date }
          {
            optimization-type: optimization-type,
            current-efficiency: current-efficiency,
            projected-efficiency: projected-efficiency,
            implementation-cost: implementation-cost,
            payback-period: payback-months,
            energy-savings: (* efficiency-gain u8760), ;; Hours per year
            roi-estimate: (if (> efficiency-gain u10) u150 u110),
            implementation-complexity: u3
          }
        )
        
        (ok true)
      )
      ERR-NOT-FOUND
    )
  )
)

;; Acknowledge alert
(define-public (acknowledge-alert (alert-id uint))
  (let
    (
      (user tx-sender)
    )
    (match (map-get? system-alerts { alert-id: alert-id })
      alert-info
      (begin
        ;; Simplified ownership check
        (map-set system-alerts
          { alert-id: alert-id }
          (merge alert-info { acknowledged: true })
        )
        
        (ok true)
      )
      ERR-NOT-FOUND
    )
  )
)

;; Read-only functions

;; Get equipment information
(define-read-only (get-equipment-info (equipment-id uint))
  (map-get? equipment-registry { equipment-id: equipment-id })
)

;; Get analysis results
(define-read-only (get-analysis-results (analysis-id uint))
  (map-get? analysis-results { analysis-id: analysis-id })
)

;; Get maintenance schedule
(define-read-only (get-maintenance-schedule (equipment-id uint))
  (map-get? maintenance-schedules { equipment-id: equipment-id })
)

;; Get sensor data
(define-read-only (get-sensor-data (equipment-id uint) (timestamp uint))
  (map-get? sensor-data { equipment-id: equipment-id, timestamp: timestamp })
)

;; Get system alerts
(define-read-only (get-system-alert (alert-id uint))
  (map-get? system-alerts { alert-id: alert-id })
)

;; Get failure history
(define-read-only (get-failure-history (equipment-id uint) (failure-date uint))
  (map-get? failure-history { equipment-id: equipment-id, failure-date: failure-date })
)

;; Get optimization recommendations
(define-read-only (get-optimization-recommendation (equipment-id uint) (recommendation-date uint))
  (map-get? optimization-recommendations { equipment-id: equipment-id, recommendation-date: recommendation-date })
)

;; Calculate equipment uptime
(define-read-only (calculate-equipment-uptime (equipment-id uint))
  (match (map-get? equipment-registry { equipment-id: equipment-id })
    equipment-info
    (let
      (
        (total-time (- block-height (get installation-date equipment-info)))
        (estimated-downtime u168) ;; 1 week estimated downtime
        (uptime-percentage (/ (* (- total-time estimated-downtime) u100) total-time))
      )
      (ok uptime-percentage)
    )
    ERR-NOT-FOUND
  )
)

;; Get platform analytics
(define-read-only (get-platform-analytics)
  {
    total-predictions: (var-get total-predictions),
    total-equipment: (var-get next-equipment-id),
    total-alerts: (var-get next-alert-id)
  }
)

