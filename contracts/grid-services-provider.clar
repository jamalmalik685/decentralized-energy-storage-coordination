;; Grid Services Provider Contract
;; Provides energy storage grid services and ancillary markets, manages frequency regulation,
;; provides backup power, supports grid stability, and generates revenue from grid services

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u600))
(define-constant err-not-found (err u601))
(define-constant err-invalid-params (err u602))
(define-constant err-service-unavailable (err u603))
(define-constant err-insufficient-capacity (err u604))
(define-constant max-response-time u30) ;; 30 seconds max response time
(define-constant min-service-duration u3600) ;; 1 hour minimum service duration

;; Data Variables
(define-data-var total-grid-services uint u0)
(define-data-var total-service-revenue uint u0)
(define-data-var grid-frequency uint u6000) ;; 60.00 Hz in centihetz
(define-data-var services-enabled bool true)

;; Grid Service Types
(define-map service-types
    { service-type: (string-ascii 30) }
    {
        compensation-rate: uint, ;; $/hour in cents
        response-time-required: uint, ;; in seconds
        min-capacity-required: uint, ;; in kW
        performance-requirements: (list 5 uint),
        market-availability: bool,
        service-priority: uint
    }
)

;; Active Grid Services
(define-map active-services
    { service-id: uint }
    {
        service-type: (string-ascii 30),
        provider-systems: (list 20 uint),
        total-capacity: uint, ;; in kW
        allocated-capacity: uint, ;; in kW
        service-start: uint,
        service-duration: uint, ;; in blocks
        compensation-rate: uint, ;; $/hour in cents
        performance-target: uint,
        current-performance: uint,
        status: (string-ascii 20)
    }
)

;; Frequency Regulation Services
(define-map frequency-regulation
    { regulation-id: uint }
    {
        target-frequency: uint, ;; in centihetz (6000 = 60.00 Hz)
        current-frequency: uint, ;; in centihetz
        regulation-signal: int, ;; positive for up-regulation, negative for down
        response-capacity: uint, ;; in kW
        participating-systems: (list 15 uint),
        service-duration: uint, ;; in blocks
        performance-score: uint, ;; 0-100
        compensation-earned: uint ;; in cents
    }
)

;; Voltage Support Services
(define-map voltage-support
    { support-id: uint }
    {
        voltage-level: (string-ascii 20), ;; transmission, distribution, local
        target-voltage: uint, ;; in volts * 10
        current-voltage: uint, ;; in volts * 10
        reactive-power-capacity: uint, ;; in kVAR
        active-power-support: uint, ;; in kW
        service-location: (string-ascii 50),
        duration: uint, ;; in blocks
        compensation-rate: uint ;; $/hour in cents
    }
)

;; Peak Shaving Services
(define-map peak-shaving
    { shaving-id: uint }
    {
        peak-threshold: uint, ;; in kW
        current-demand: uint, ;; in kW
        shaving-capacity: uint, ;; in kW
        participating-systems: (list 12 uint),
        event-duration: uint, ;; in blocks
        reduction-achieved: uint, ;; in kW
        compensation-earned: uint, ;; in cents
        event-status: (string-ascii 20)
    }
)

;; Emergency Response Services
(define-map emergency-response
    { emergency-id: uint }
    {
        emergency-type: (string-ascii 30), ;; blackout, frequency-deviation, voltage-collapse
        severity-level: uint, ;; 1-5
        response-time: uint, ;; in seconds
        capacity-deployed: uint, ;; in kW
        response-duration: uint, ;; in blocks
        participating-systems: (list 25 uint),
        grid-impact: uint, ;; customers served
        emergency-compensation: uint ;; $/hour in cents
    }
)

;; Service Performance Tracking
(define-map service-performance
    { provider-system: uint, service-type: (string-ascii 30) }
    {
        availability-rate: uint, ;; percentage
        response-time-avg: uint, ;; in seconds
        performance-score: uint, ;; 0-100
        services-completed: uint,
        total-compensation: uint, ;; in cents
        reliability-rating: uint, ;; 0-100
        last-service-date: uint
    }
)

;; Grid Status Monitoring
(define-map grid-status
    { timestamp: uint }
    {
        system-frequency: uint, ;; in centihetz
        voltage-levels: (list 5 uint), ;; different voltage levels
        load-demand: uint, ;; in MW
        renewable-generation: uint, ;; in MW
        storage-deployment: uint, ;; in MW
        grid-stability-index: uint ;; 0-100
    }
)

;; Revenue Tracking
(define-map revenue-tracking
    { provider-system: uint, period: uint }
    {
        frequency-regulation-revenue: uint,
        voltage-support-revenue: uint,
        peak-shaving-revenue: uint,
        emergency-response-revenue: uint,
        total-revenue: uint,
        service-hours: uint,
        performance-bonus: uint
    }
)

;; Public Functions

;; Register grid service type
(define-public (register-service-type (service-type (string-ascii 30)) (compensation-rate uint) (response-time uint) (min-capacity uint) (requirements (list 5 uint)))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (> compensation-rate u0) err-invalid-params)
        (asserts! (<= response-time max-response-time) err-invalid-params)
        (asserts! (> min-capacity u0) err-invalid-params)
        
        (map-set service-types
            { service-type: service-type }
            {
                compensation-rate: compensation-rate,
                response-time-required: response-time,
                min-capacity-required: min-capacity,
                performance-requirements: requirements,
                market-availability: true,
                service-priority: (calculate-service-priority service-type compensation-rate)
            }
        )
        
        (ok true)
    )
)

;; Activate grid service
(define-public (activate-grid-service (service-id uint) (service-type (string-ascii 30)) (provider-systems (list 20 uint)) (total-capacity uint) (duration uint))
    (let (
        (service-config (unwrap! (map-get? service-types { service-type: service-type }) err-not-found))
        (current-block stacks-block-height)
    )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (get market-availability service-config) err-service-unavailable)
        (asserts! (>= total-capacity (get min-capacity-required service-config)) err-insufficient-capacity)
        (asserts! (>= duration min-service-duration) err-invalid-params)
        
        (map-set active-services
            { service-id: service-id }
            {
                service-type: service-type,
                provider-systems: provider-systems,
                total-capacity: total-capacity,
                allocated-capacity: u0,
                service-start: current-block,
                service-duration: duration,
                compensation-rate: (get compensation-rate service-config),
                performance-target: u90, ;; 90% performance target
                current-performance: u0,
                status: "active"
            }
        )
        
        (var-set total-grid-services (+ (var-get total-grid-services) u1))
        (ok true)
    )
)

;; Provide frequency regulation service
(define-public (provide-frequency-regulation (regulation-id uint) (target-freq uint) (current-freq uint) (response-capacity uint) (participating-systems (list 15 uint)))
    (let (
        (frequency-deviation (if (> current-freq target-freq) (- current-freq target-freq) (- target-freq current-freq)))
        (regulation-signal (if (> current-freq target-freq) (to-int (- u0 response-capacity)) (to-int response-capacity)))
        (current-block stacks-block-height)
    )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (> response-capacity u0) err-invalid-params)
        (asserts! (> frequency-deviation u5) err-invalid-params) ;; Only respond to deviations > 0.05 Hz
        
        (map-set frequency-regulation
            { regulation-id: regulation-id }
            {
                target-frequency: target-freq,
                current-frequency: current-freq,
                regulation-signal: regulation-signal,
                response-capacity: response-capacity,
                participating-systems: participating-systems,
                service-duration: u720, ;; Default 1 hour service
                performance-score: u90,
                compensation-earned: (* response-capacity u50)
            }
        )
        
        ;; Update grid frequency
        (var-set grid-frequency current-freq)
        (ok true)
    )
)

;; Provide voltage support service
(define-public (provide-voltage-support (support-id uint) (voltage-level (string-ascii 20)) (target-voltage uint) (current-voltage uint) (reactive-capacity uint) (location (string-ascii 50)))
    (let (
        (voltage-deviation (if (> current-voltage target-voltage) (- current-voltage target-voltage) (- target-voltage current-voltage)))
        (compensation (calculate-voltage-compensation voltage-level reactive-capacity))
    )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (> reactive-capacity u0) err-invalid-params)
        (asserts! (> voltage-deviation u50) err-invalid-params) ;; 5V deviation minimum
        
        (map-set voltage-support
            { support-id: support-id }
            {
                voltage-level: voltage-level,
                target-voltage: target-voltage,
                current-voltage: current-voltage,
                reactive-power-capacity: reactive-capacity,
                active-power-support: (/ reactive-capacity u2), ;; Simplified active power
                service-location: location,
                duration: u360, ;; 30 minutes default
                compensation-rate: compensation
            }
        )
        
        (ok true)
    )
)

;; Execute peak shaving service
(define-public (execute-peak-shaving (shaving-id uint) (peak-threshold uint) (current-demand uint) (shaving-capacity uint) (participating-systems (list 12 uint)))
    (let (
        (demand-excess (if (> current-demand peak-threshold) (- current-demand peak-threshold) u0))
        (shaving-needed (min demand-excess shaving-capacity))
        (compensation (calculate-peak-shaving-compensation shaving-needed))
    )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (> current-demand peak-threshold) err-invalid-params)
        (asserts! (> shaving-capacity u0) err-invalid-params)
        
        (map-set peak-shaving
            { shaving-id: shaving-id }
            {
                peak-threshold: peak-threshold,
                current-demand: current-demand,
                shaving-capacity: shaving-capacity,
                participating-systems: participating-systems,
                event-duration: u72, ;; 6 minutes default
                reduction-achieved: shaving-needed,
                compensation-earned: compensation,
                event-status: "active"
            }
        )
        
        (var-set total-service-revenue (+ (var-get total-service-revenue) compensation))
        (ok true)
    )
)

;; Handle emergency grid response
(define-public (handle-emergency-response (emergency-id uint) (emergency-type (string-ascii 30)) (severity uint) (capacity-needed uint) (participating-systems (list 25 uint)))
    (let (
        (response-time (calculate-emergency-response-time severity))
        (emergency-compensation (calculate-emergency-compensation emergency-type severity capacity-needed))
        (current-block stacks-block-height)
    )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= severity u5) err-invalid-params)
        (asserts! (> capacity-needed u0) err-invalid-params)
        
        (map-set emergency-response
            { emergency-id: emergency-id }
            {
                emergency-type: emergency-type,
                severity-level: severity,
                response-time: response-time,
                capacity-deployed: capacity-needed,
                response-duration: (* severity u180), ;; Duration based on severity
                participating-systems: participating-systems,
                grid-impact: (* capacity-needed u100), ;; Simplified customer impact
                emergency-compensation: emergency-compensation
            }
        )
        
        (var-set total-service-revenue (+ (var-get total-service-revenue) emergency-compensation))
        (ok true)
    )
)

;; Read-only Functions

;; Get active service details
(define-read-only (get-active-service (service-id uint))
    (map-get? active-services { service-id: service-id })
)

;; Get frequency regulation data
(define-read-only (get-frequency-regulation (regulation-id uint))
    (map-get? frequency-regulation { regulation-id: regulation-id })
)

;; Get voltage support data
(define-read-only (get-voltage-support (support-id uint))
    (map-get? voltage-support { support-id: support-id })
)

;; Get peak shaving data
(define-read-only (get-peak-shaving (shaving-id uint))
    (map-get? peak-shaving { shaving-id: shaving-id })
)

;; Get emergency response data
(define-read-only (get-emergency-response (emergency-id uint))
    (map-get? emergency-response { emergency-id: emergency-id })
)

;; Get service performance
(define-read-only (get-service-performance (provider-system uint) (service-type (string-ascii 30)))
    (map-get? service-performance { provider-system: provider-system, service-type: service-type })
)

;; Get current grid status
(define-read-only (get-current-grid-status)
    {
        current-frequency: (var-get grid-frequency),
        total-services: (var-get total-grid-services),
        total-revenue: (var-get total-service-revenue),
        services-enabled: (var-get services-enabled)
    }
)

;; Calculate total service revenue for system
(define-read-only (calculate-total-revenue (provider-system uint) (period uint))
    (map-get? revenue-tracking { provider-system: provider-system, period: period })
)

;; Private Functions

;; Calculate service priority
(define-private (calculate-service-priority (service-type (string-ascii 30)) (compensation uint))
    (if (is-eq service-type "emergency-response")
        u1 ;; Highest priority
        (if (is-eq service-type "frequency-regulation")
            u2
            (if (> compensation u5000)
                u3
                u4
            )
        )
    )
)

;; Calculate frequency performance score
(define-private (calculate-frequency-performance (deviation uint) (capacity uint))
    (let (
        (base-score u90)
        (deviation-penalty (/ deviation u2))
        (capacity-bonus (/ capacity u1000))
    )
        (+ (- base-score deviation-penalty) capacity-bonus)
    )
)

;; Calculate frequency regulation compensation
(define-private (calculate-frequency-compensation (capacity uint))
    (* capacity u50) ;; $0.50 per kW-hour
)

;; Calculate voltage support compensation
(define-private (calculate-voltage-compensation (voltage-level (string-ascii 20)) (reactive-capacity uint))
    (if (is-eq voltage-level "transmission")
        (* reactive-capacity u75) ;; Higher rate for transmission
        (* reactive-capacity u45) ;; Lower rate for distribution
    )
)

;; Calculate peak shaving compensation
(define-private (calculate-peak-shaving-compensation (reduction-achieved uint))
    (* reduction-achieved u100) ;; $1.00 per kW reduced
)

;; Calculate emergency compensation
(define-private (calculate-emergency-compensation (emergency-type (string-ascii 30)) (severity uint) (capacity uint))
    (let (
        (base-rate u200) ;; $2.00 per kW base rate
        (severity-multiplier (+ u100 (* severity u50))) ;; 1.5x to 3.5x based on severity
    )
        (/ (* (* capacity base-rate) severity-multiplier) u100)
    )
)

;; Calculate emergency response time
(define-private (calculate-emergency-response-time (severity uint))
    (if (<= severity u2)
        u30 ;; 30 seconds for low severity
        (if (<= severity u4)
            u15 ;; 15 seconds for medium severity
            u5  ;; 5 seconds for high severity
        )
    )
)

;; Min function helper
(define-private (min (a uint) (b uint))
    (if (< a b) a b)
)

