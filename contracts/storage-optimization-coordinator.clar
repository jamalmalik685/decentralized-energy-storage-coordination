;; Storage Optimization Coordinator Contract
;; Coordinates energy storage operations and optimization strategies, manages charging and discharging cycles,
;; optimizes energy arbitrage, provides grid services, and maximizes storage value

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u500))
(define-constant err-not-found (err u501))
(define-constant err-invalid-params (err u502))
(define-constant err-insufficient-capacity (err u503))
(define-constant err-system-offline (err u504))
(define-constant max-storage-capacity u100000) ;; 100 MWh in kWh
(define-constant min-state-of-charge u20) ;; 20% minimum SOC

;; Data Variables
(define-data-var total-storage-systems uint u0)
(define-data-var total-energy-stored uint u0)
(define-data-var total-revenue uint u0)
(define-data-var optimization-enabled bool true)

;; Storage Systems Registry
(define-map storage-systems
    { system-id: uint }
    {
        owner: principal,
        capacity: uint, ;; in kWh
        current-charge: uint, ;; in kWh
        max-charge-rate: uint, ;; in kW
        max-discharge-rate: uint, ;; in kW
        efficiency: uint, ;; percentage (0-100)
        location: (string-ascii 50),
        status: (string-ascii 20),
        installation-date: uint
    }
)

;; Energy Market Prices
(define-map energy-prices
    { timestamp: uint }
    {
        real-time-price: uint, ;; $/MWh in cents
        day-ahead-price: uint, ;; $/MWh in cents
        ancillary-price: uint, ;; $/MWh in cents
        peak-demand-price: uint, ;; $/kW in cents
        carbon-price: uint, ;; $/ton CO2 in cents
        renewable-credit: uint ;; $/MWh in cents
    }
)

;; Optimization Schedules
(define-map optimization-schedules
    { system-id: uint, schedule-id: uint }
    {
        start-time: uint,
        end-time: uint,
        operation-type: (string-ascii 20), ;; charge, discharge, hold
        target-power: uint, ;; in kW
        target-energy: uint, ;; in kWh
        expected-revenue: uint, ;; in cents
        priority-level: uint,
        execution-status: (string-ascii 20)
    }
)

;; Arbitrage Opportunities
(define-map arbitrage-opportunities
    { opportunity-id: uint }
    {
        buy-timestamp: uint,
        sell-timestamp: uint,
        buy-price: uint, ;; $/MWh in cents
        sell-price: uint, ;; $/MWh in cents
        energy-amount: uint, ;; in kWh
        profit-margin: uint, ;; in cents
        risk-score: uint, ;; 0-100
        execution-probability: uint ;; 0-100
    }
)

;; Grid Services
(define-map grid-services
    { service-id: uint }
    {
        service-type: (string-ascii 30), ;; frequency-regulation, voltage-support, peak-shaving
        participating-systems: (list 10 uint),
        service-duration: uint, ;; in blocks
        compensation-rate: uint, ;; $/hour in cents
        performance-requirements: (list 5 uint),
        availability-window: uint,
        revenue-generated: uint
    }
)

;; Performance Metrics
(define-map system-performance
    { system-id: uint, period: uint }
    {
        energy-charged: uint, ;; in kWh
        energy-discharged: uint, ;; in kWh
        revenue-generated: uint, ;; in cents
        efficiency-achieved: uint, ;; percentage
        cycles-completed: uint,
        availability-rate: uint, ;; percentage
        degradation-rate: uint, ;; percentage per year
        grid-services-provided: uint
    }
)

;; Market Participation
(define-map market-participation
    { system-id: uint, market-type: (string-ascii 20) }
    {
        participation-status: bool,
        bid-price: uint, ;; $/MWh in cents
        bid-quantity: uint, ;; in kWh
        cleared-quantity: uint, ;; in kWh
        settlement-price: uint, ;; $/MWh in cents
        revenue-earned: uint, ;; in cents
        participation-history: (list 24 bool)
    }
)

;; Public Functions

;; Register storage system
(define-public (register-storage-system (system-id uint) (owner principal) (capacity uint) (max-charge-rate uint) (max-discharge-rate uint) (efficiency uint) (location (string-ascii 50)))
    (let (
        (current-block stacks-block-height)
    )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= capacity max-storage-capacity) err-invalid-params)
        (asserts! (and (> max-charge-rate u0) (> max-discharge-rate u0)) err-invalid-params)
        (asserts! (and (>= efficiency u70) (<= efficiency u100)) err-invalid-params)
        (asserts! (is-none (map-get? storage-systems { system-id: system-id })) (err u505))
        
        (map-set storage-systems
            { system-id: system-id }
            {
                owner: owner,
                capacity: capacity,
                current-charge: (/ (* capacity u50) u100), ;; Start at 50% SOC
                max-charge-rate: max-charge-rate,
                max-discharge-rate: max-discharge-rate,
                efficiency: efficiency,
                location: location,
                status: "online",
                installation-date: current-block
            }
        )
        
        (var-set total-storage-systems (+ (var-get total-storage-systems) u1))
        (var-set total-energy-stored (+ (var-get total-energy-stored) (/ (* capacity u50) u100)))
        (ok true)
    )
)

;; Update energy prices
(define-public (update-energy-prices (timestamp uint) (rt-price uint) (da-price uint) (anc-price uint) (peak-price uint) (carbon-price uint) (renewable-credit uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (> timestamp u0) err-invalid-params)
        
        (map-set energy-prices
            { timestamp: timestamp }
            {
                real-time-price: rt-price,
                day-ahead-price: da-price,
                ancillary-price: anc-price,
                peak-demand-price: peak-price,
                carbon-price: carbon-price,
                renewable-credit: renewable-credit
            }
        )
        
        (ok true)
    )
)

;; Create optimization schedule
(define-public (create-optimization-schedule (system-id uint) (schedule-id uint) (start-time uint) (end-time uint) (operation-type (string-ascii 20)) (target-power uint) (target-energy uint))
    (let (
        (system (unwrap! (map-get? storage-systems { system-id: system-id }) err-not-found))
        (expected-revenue (calculate-expected-revenue operation-type target-energy start-time))
    )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-eq (get status system) "online") err-system-offline)
        (asserts! (< start-time end-time) err-invalid-params)
        (asserts! (validate-operation-capacity system operation-type target-power target-energy) err-insufficient-capacity)
        
        (map-set optimization-schedules
            { system-id: system-id, schedule-id: schedule-id }
            {
                start-time: start-time,
                end-time: end-time,
                operation-type: operation-type,
                target-power: target-power,
                target-energy: target-energy,
                expected-revenue: expected-revenue,
                priority-level: (calculate-priority operation-type expected-revenue),
                execution-status: "scheduled"
            }
        )
        
        (ok true)
    )
)

;; Execute storage operation
(define-public (execute-storage-operation (system-id uint) (schedule-id uint) (actual-energy uint) (actual-revenue uint))
    (let (
        (system (unwrap! (map-get? storage-systems { system-id: system-id }) err-not-found))
        (schedule (unwrap! (map-get? optimization-schedules { system-id: system-id, schedule-id: schedule-id }) err-not-found))
        (operation-type (get operation-type schedule))
        (new-charge (update-system-charge system operation-type actual-energy))
    )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-eq (get execution-status schedule) "scheduled") err-invalid-params)
        
        ;; Update system state
        (map-set storage-systems
            { system-id: system-id }
            (merge system {
                current-charge: new-charge
            })
        )
        
        ;; Update schedule status
        (map-set optimization-schedules
            { system-id: system-id, schedule-id: schedule-id }
            (merge schedule {
                execution-status: "completed"
            })
        )
        
        ;; Update revenue tracking
        (var-set total-revenue (+ (var-get total-revenue) actual-revenue))
        
        (ok true)
    )
)

;; Identify arbitrage opportunity
(define-public (identify-arbitrage-opportunity (opportunity-id uint) (buy-time uint) (sell-time uint) (energy-amount uint))
    (let (
        (buy-price-data (unwrap! (map-get? energy-prices { timestamp: buy-time }) err-not-found))
        (sell-price-data (unwrap! (map-get? energy-prices { timestamp: sell-time }) err-not-found))
        (buy-price (get real-time-price buy-price-data))
        (sell-price (get real-time-price sell-price-data))
        (profit-margin (calculate-arbitrage-profit buy-price sell-price energy-amount))
    )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (> sell-price buy-price) err-invalid-params)
        (asserts! (> profit-margin u0) err-invalid-params)
        
        (map-set arbitrage-opportunities
            { opportunity-id: opportunity-id }
            {
                buy-timestamp: buy-time,
                sell-timestamp: sell-time,
                buy-price: buy-price,
                sell-price: sell-price,
                energy-amount: energy-amount,
                profit-margin: profit-margin,
                risk-score: (calculate-risk-score buy-price sell-price),
                execution-probability: u85
            }
        )
        
        (ok true)
    )
)

;; Read-only Functions

;; Get storage system details
(define-read-only (get-storage-system (system-id uint))
    (map-get? storage-systems { system-id: system-id })
)

;; Get optimization schedule
(define-read-only (get-optimization-schedule (system-id uint) (schedule-id uint))
    (map-get? optimization-schedules { system-id: system-id, schedule-id: schedule-id })
)

;; Get energy prices
(define-read-only (get-energy-prices (timestamp uint))
    (map-get? energy-prices { timestamp: timestamp })
)

;; Get arbitrage opportunity
(define-read-only (get-arbitrage-opportunity (opportunity-id uint))
    (map-get? arbitrage-opportunities { opportunity-id: opportunity-id })
)

;; Get system performance
(define-read-only (get-system-performance (system-id uint) (period uint))
    (map-get? system-performance { system-id: system-id, period: period })
)

;; Get platform statistics
(define-read-only (get-platform-stats)
    {
        total-systems: (var-get total-storage-systems),
        total-energy-stored: (var-get total-energy-stored),
        total-revenue: (var-get total-revenue),
        optimization-enabled: (var-get optimization-enabled)
    }
)

;; Calculate system utilization
(define-read-only (calculate-system-utilization (system-id uint))
    (match (map-get? storage-systems { system-id: system-id })
        system (
            let (
                (capacity (get capacity system))
                (current-charge (get current-charge system))
                (utilization-rate (/ (* current-charge u100) capacity))
            )
            (some {
                capacity: capacity,
                current-charge: current-charge,
                utilization-rate: utilization-rate,
                available-charge-capacity: (- capacity current-charge),
                available-discharge-capacity: current-charge
            })
        )
        none
    )
)

;; Private Functions

;; Calculate expected revenue
(define-private (calculate-expected-revenue (operation-type (string-ascii 20)) (energy uint) (timestamp uint))
    (match (map-get? energy-prices { timestamp: timestamp })
        prices (
            if (is-eq operation-type "discharge")
                (* energy (get real-time-price prices))
                u0
        )
        u100 ;; Default revenue estimate
    )
)

;; Calculate priority level
(define-private (calculate-priority (operation-type (string-ascii 20)) (expected-revenue uint))
    (if (is-eq operation-type "discharge")
        (if (> expected-revenue u10000) u1 u2)
        u3
    )
)

;; Validate operation capacity
(define-private (validate-operation-capacity (system {owner: principal, capacity: uint, current-charge: uint, max-charge-rate: uint, max-discharge-rate: uint, efficiency: uint, location: (string-ascii 50), status: (string-ascii 20), installation-date: uint}) (operation-type (string-ascii 20)) (target-power uint) (target-energy uint))
    (if (is-eq operation-type "charge")
        (and 
            (<= target-power (get max-charge-rate system))
            (<= (+ (get current-charge system) target-energy) (get capacity system))
        )
        (if (is-eq operation-type "discharge")
            (and
                (<= target-power (get max-discharge-rate system))
                (<= target-energy (get current-charge system))
                (>= (- (get current-charge system) target-energy) (/ (* (get capacity system) min-state-of-charge) u100))
            )
            true
        )
    )
)

;; Update system charge
(define-private (update-system-charge (system {owner: principal, capacity: uint, current-charge: uint, max-charge-rate: uint, max-discharge-rate: uint, efficiency: uint, location: (string-ascii 50), status: (string-ascii 20), installation-date: uint}) (operation-type (string-ascii 20)) (energy uint))
    (if (is-eq operation-type "charge")
        (+ (get current-charge system) (/ (* energy (get efficiency system)) u100))
        (if (is-eq operation-type "discharge")
            (- (get current-charge system) energy)
            (get current-charge system)
        )
    )
)

;; Calculate arbitrage profit
(define-private (calculate-arbitrage-profit (buy-price uint) (sell-price uint) (energy uint))
    (if (> sell-price buy-price)
        (* (- sell-price buy-price) (/ energy u1000)) ;; Convert kWh to MWh
        u0
    )
)

;; Calculate risk score
(define-private (calculate-risk-score (buy-price uint) (sell-price uint))
    (let (
        (price-spread (- sell-price buy-price))
        (volatility-factor (/ price-spread buy-price))
    )
        (if (> volatility-factor u50)
            u30 ;; High risk
            (if (> volatility-factor u20)
                u15 ;; Medium risk
                u5  ;; Low risk
            )
        )
    )
)

