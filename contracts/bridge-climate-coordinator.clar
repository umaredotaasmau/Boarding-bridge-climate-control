;; title: bridge-climate-coordinator
;; version: 1.0.0
;; summary: Maintain bridge HVAC systems, monitor temperatures, coordinate repairs, ensure passenger comfort, and prevent service disruptions
;; description: Passenger comfort platform that manages jet bridge HVAC systems, monitors temperature and humidity,
;;              coordinates maintenance and repairs, ensures comfortable boarding conditions, and prevents equipment
;;              failures that could disrupt airport operations.

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-input (err u103))
(define-constant err-system-offline (err u104))

;; System status
(define-constant status-operational u1)
(define-constant status-maintenance u2)
(define-constant status-repair-needed u3)
(define-constant status-offline u4)

;; Temperature thresholds (in Fahrenheit * 10 for precision)
(define-constant temp-min-acceptable u650) ;; 65.0F
(define-constant temp-max-acceptable u780) ;; 78.0F
(define-constant temp-critical-low u600) ;; 60.0F
(define-constant temp-critical-high u850) ;; 85.0F

;; Data Variables
(define-data-var bridge-counter uint u0)
(define-data-var reading-counter uint u0)
(define-data-var repair-counter uint u0)
(define-data-var maintenance-counter uint u0)

;; Data Maps

;; Bridge HVAC Systems
(define-map bridge-systems
  { bridge-id: uint }
  {
    gate: (string-ascii 10),
    airport-code: (string-ascii 4),
    installed-at: uint,
    last-maintenance: uint,
    status: uint,
    operator: principal
  }
)

;; Climate Readings
(define-map climate-readings
  { reading-id: uint }
  {
    bridge-id: uint,
    temperature: uint,
    humidity: uint,
    recorded-at: uint,
    recorded-by: principal,
    within-range: bool
  }
)

;; Repair Requests
(define-map repair-requests
  { repair-id: uint }
  {
    bridge-id: uint,
    issue-description: (string-ascii 512),
    reported-at: uint,
    reported-by: principal,
    completed: bool,
    completed-at: uint,
    priority: uint
  }
)

;; Maintenance Schedule
(define-map maintenance-schedules
  { maintenance-id: uint }
  {
    bridge-id: uint,
    scheduled-at: uint,
    completed: bool,
    completed-at: uint,
    technician: (optional principal),
    notes: (string-ascii 256)
  }
)

;; Service Disruptions
(define-map service-disruptions
  { bridge-id: uint, disruption-index: uint }
  {
    start-time: uint,
    end-time: uint,
    reason: (string-ascii 256),
    flights-affected: uint
  }
)

;; Public Functions

;; Register a new bridge HVAC system
(define-public (register-bridge-system (gate (string-ascii 10)) (airport-code (string-ascii 4)))
  (let
    (
      (new-bridge-id (+ (var-get bridge-counter) u1))
    )
    (asserts! (> (len gate) u0) err-invalid-input)
    (asserts! (> (len airport-code) u0) err-invalid-input)
    
    (map-set bridge-systems
      { bridge-id: new-bridge-id }
      {
        gate: gate,
        airport-code: airport-code,
        installed-at: block-height,
        last-maintenance: block-height,
        status: status-operational,
        operator: tx-sender
      }
    )
    (var-set bridge-counter new-bridge-id)
    (ok new-bridge-id)
  )
)

;; Record a climate reading
(define-public (record-climate-reading (bridge-id uint) (temperature uint) (humidity uint))
  (let
    (
      (bridge (unwrap! (map-get? bridge-systems { bridge-id: bridge-id }) err-not-found))
      (new-reading-id (+ (var-get reading-counter) u1))
      (within-range (and (>= temperature temp-min-acceptable)
                        (<= temperature temp-max-acceptable)))
    )
    (asserts! (is-eq (get operator bridge) tx-sender) err-unauthorized)
    (asserts! (> temperature u0) err-invalid-input)
    (asserts! (<= humidity u100) err-invalid-input)
    
    (map-set climate-readings
      { reading-id: new-reading-id }
      {
        bridge-id: bridge-id,
        temperature: temperature,
        humidity: humidity,
        recorded-at: block-height,
        recorded-by: tx-sender,
        within-range: within-range
      }
    )
    (var-set reading-counter new-reading-id)
    (ok new-reading-id)
  )
)

;; Submit a repair request
(define-public (submit-repair-request (bridge-id uint) (issue-description (string-ascii 512)) (priority uint))
  (let
    (
      (bridge (unwrap! (map-get? bridge-systems { bridge-id: bridge-id }) err-not-found))
      (new-repair-id (+ (var-get repair-counter) u1))
    )
    (asserts! (> (len issue-description) u0) err-invalid-input)
    (asserts! (<= priority u5) err-invalid-input)
    
    (map-set repair-requests
      { repair-id: new-repair-id }
      {
        bridge-id: bridge-id,
        issue-description: issue-description,
        reported-at: block-height,
        reported-by: tx-sender,
        completed: false,
        completed-at: u0,
        priority: priority
      }
    )
    
    ;; Update bridge status if high priority
    (if (>= priority u4)
      (map-set bridge-systems
        { bridge-id: bridge-id }
        (merge bridge { status: status-repair-needed })
      )
      true
    )
    
    (var-set repair-counter new-repair-id)
    (ok new-repair-id)
  )
)

;; Complete a repair request
(define-public (complete-repair (repair-id uint))
  (let
    (
      (repair (unwrap! (map-get? repair-requests { repair-id: repair-id }) err-not-found))
      (bridge-id (get bridge-id repair))
      (bridge (unwrap! (map-get? bridge-systems { bridge-id: bridge-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (not (get completed repair)) err-invalid-input)
    
    (map-set repair-requests
      { repair-id: repair-id }
      (merge repair {
        completed: true,
        completed-at: block-height
      })
    )
    
    ;; Update bridge status to operational
    (map-set bridge-systems
      { bridge-id: bridge-id }
      (merge bridge { status: status-operational })
    )
    (ok true)
  )
)

;; Schedule maintenance
(define-public (schedule-maintenance (bridge-id uint) (scheduled-at uint))
  (let
    (
      (bridge (unwrap! (map-get? bridge-systems { bridge-id: bridge-id }) err-not-found))
      (new-maintenance-id (+ (var-get maintenance-counter) u1))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (>= scheduled-at block-height) err-invalid-input)
    
    (map-set maintenance-schedules
      { maintenance-id: new-maintenance-id }
      {
        bridge-id: bridge-id,
        scheduled-at: scheduled-at,
        completed: false,
        completed-at: u0,
        technician: none,
        notes: ""
      }
    )
    (var-set maintenance-counter new-maintenance-id)
    (ok new-maintenance-id)
  )
)

;; Complete maintenance
(define-public (complete-maintenance (maintenance-id uint) (technician principal) (notes (string-ascii 256)))
  (let
    (
      (maintenance (unwrap! (map-get? maintenance-schedules { maintenance-id: maintenance-id }) err-not-found))
      (bridge-id (get bridge-id maintenance))
      (bridge (unwrap! (map-get? bridge-systems { bridge-id: bridge-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (not (get completed maintenance)) err-invalid-input)
    
    (map-set maintenance-schedules
      { maintenance-id: maintenance-id }
      (merge maintenance {
        completed: true,
        completed-at: block-height,
        technician: (some technician),
        notes: notes
      })
    )
    
    ;; Update last maintenance timestamp
    (map-set bridge-systems
      { bridge-id: bridge-id }
      (merge bridge { last-maintenance: block-height })
    )
    (ok true)
  )
)

;; Record a service disruption
(define-public (record-disruption (bridge-id uint) (reason (string-ascii 256)) (flights-affected uint))
  (let
    (
      (bridge (unwrap! (map-get? bridge-systems { bridge-id: bridge-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> (len reason) u0) err-invalid-input)
    
    (map-set service-disruptions
      { bridge-id: bridge-id, disruption-index: u0 }
      {
        start-time: block-height,
        end-time: u0,
        reason: reason,
        flights-affected: flights-affected
      }
    )
    (ok true)
  )
)

;; Update system status
(define-public (update-bridge-status (bridge-id uint) (new-status uint))
  (let
    (
      (bridge (unwrap! (map-get? bridge-systems { bridge-id: bridge-id }) err-not-found))
    )
    (asserts! (is-eq (get operator bridge) tx-sender) err-unauthorized)
    (asserts! (or (is-eq new-status status-operational)
                  (is-eq new-status status-maintenance)
                  (is-eq new-status status-repair-needed)
                  (is-eq new-status status-offline)) err-invalid-input)
    
    (map-set bridge-systems
      { bridge-id: bridge-id }
      (merge bridge { status: new-status })
    )
    (ok true)
  )
)

;; Read-only Functions

(define-read-only (get-bridge-system (bridge-id uint))
  (map-get? bridge-systems { bridge-id: bridge-id })
)

(define-read-only (get-climate-reading (reading-id uint))
  (map-get? climate-readings { reading-id: reading-id })
)

(define-read-only (get-repair-request (repair-id uint))
  (map-get? repair-requests { repair-id: repair-id })
)

(define-read-only (get-maintenance-schedule (maintenance-id uint))
  (map-get? maintenance-schedules { maintenance-id: maintenance-id })
)

(define-read-only (get-service-disruption (bridge-id uint) (disruption-index uint))
  (map-get? service-disruptions { bridge-id: bridge-id, disruption-index: disruption-index })
)

(define-read-only (is-temperature-critical (temperature uint))
  (or (<= temperature temp-critical-low)
      (>= temperature temp-critical-high))
)

(define-read-only (needs-maintenance (bridge-id uint))
  (match (map-get? bridge-systems { bridge-id: bridge-id })
    bridge
      (> (- block-height (get last-maintenance bridge)) u10000)
    false
  )
)

(define-read-only (get-bridge-counter)
  (ok (var-get bridge-counter))
)

(define-read-only (get-reading-counter)
  (ok (var-get reading-counter))
)

(define-read-only (get-repair-counter)
  (ok (var-get repair-counter))
)

