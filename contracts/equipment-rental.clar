;; Agricultural Equipment Sharing Platform
;; A smart contract for farm machinery rental with availability scheduling, 
;; maintenance tracking, and usage-based pricing

;; Error constants
(define-constant ERR-NOT-OWNER (err u100))
(define-constant ERR-EQUIPMENT-NOT-FOUND (err u101))
(define-constant ERR-EQUIPMENT-NOT-AVAILABLE (err u102))
(define-constant ERR-INSUFFICIENT-PAYMENT (err u103))
(define-constant ERR-RENTAL-NOT-FOUND (err u104))
(define-constant ERR-NOT-RENTER (err u105))
(define-constant ERR-RENTAL-ALREADY-ENDED (err u106))
(define-constant ERR-MAINTENANCE-REQUIRED (err u107))

;; Data variables
(define-data-var next-equipment-id uint u1)
(define-data-var next-rental-id uint u1)
(define-data-var platform-fee uint u50) ;; 0.5% fee

;; Equipment data structure
(define-map equipment
  { equipment-id: uint }
  {
    owner: principal,
    name: (string-ascii 64),
    category: (string-ascii 32),
    hourly-rate: uint,
    is-available: bool,
    location: (string-ascii 100),
    maintenance-due: uint,
    usage-hours: uint,
    created-at: uint
  }
)

;; Rental data structure
(define-map rentals
  { rental-id: uint }
  {
    equipment-id: uint,
    renter: principal,
    owner: principal,
    start-block: uint,
    duration-hours: uint,
    total-cost: uint,
    is-active: bool,
    ended-at: (optional uint)
  }
)

;; Equipment availability schedule
(define-map equipment-schedule
  { equipment-id: uint, start-block: uint }
  { end-block: uint, renter: principal }
)

;; Maintenance records
(define-map maintenance-log
  { equipment-id: uint, log-id: uint }
  {
    performed-at: uint,
    description: (string-ascii 200),
    cost: uint,
    next-due: uint
  }
)

;; Register new equipment
(define-public (register-equipment 
  (name (string-ascii 64))
  (category (string-ascii 32))
  (hourly-rate uint)
  (location (string-ascii 100))
  (maintenance-interval uint))
  (let 
    (
      (equipment-id (var-get next-equipment-id))
      (current-block stacks-block-height)
    )
    (map-set equipment
      { equipment-id: equipment-id }
      {
        owner: tx-sender,
        name: name,
        category: category,
        hourly-rate: hourly-rate,
        is-available: true,
        location: location,
        maintenance-due: (+ current-block maintenance-interval),
        usage-hours: u0,
        created-at: current-block
      }
    )
    (var-set next-equipment-id (+ equipment-id u1))
    (ok equipment-id)
  )
)

;; Rent equipment
(define-public (rent-equipment (equipment-id uint) (duration-hours uint))
  (let 
    (
      (equipment-data (unwrap! (map-get? equipment { equipment-id: equipment-id }) ERR-EQUIPMENT-NOT-FOUND))
      (rental-id (var-get next-rental-id))
      (hourly-rate (get hourly-rate equipment-data))
      (total-cost (* hourly-rate duration-hours))
      (platform-fee-amount (/ (* total-cost (var-get platform-fee)) u10000))
      (owner-payment (- total-cost platform-fee-amount))
      (current-block stacks-block-height)
    )
    ;; Check if equipment is available and not due for maintenance
    (asserts! (get is-available equipment-data) ERR-EQUIPMENT-NOT-AVAILABLE)
    (asserts! (> (get maintenance-due equipment-data) current-block) ERR-MAINTENANCE-REQUIRED)
    
    ;; Transfer payment
    (try! (stx-transfer? total-cost tx-sender (as-contract tx-sender)))
    (try! (as-contract (stx-transfer? owner-payment tx-sender (get owner equipment-data))))
    
    ;; Create rental record
    (map-set rentals
      { rental-id: rental-id }
      {
        equipment-id: equipment-id,
        renter: tx-sender,
        owner: (get owner equipment-data),
        start-block: current-block,
        duration-hours: duration-hours,
        total-cost: total-cost,
        is-active: true,
        ended-at: none
      }
    )
    
    ;; Update equipment availability
    (map-set equipment
      { equipment-id: equipment-id }
      (merge equipment-data { is-available: false })
    )
    
    ;; Set equipment schedule
    (map-set equipment-schedule
      { equipment-id: equipment-id, start-block: current-block }
      { end-block: (+ current-block (* duration-hours u6)), renter: tx-sender }
    )
    
    (var-set next-rental-id (+ rental-id u1))
    (ok rental-id)
  )
)

;; End rental
(define-public (end-rental (rental-id uint))
  (let 
    (
      (rental-data (unwrap! (map-get? rentals { rental-id: rental-id }) ERR-RENTAL-NOT-FOUND))
      (equipment-id (get equipment-id rental-data))
      (equipment-data (unwrap! (map-get? equipment { equipment-id: equipment-id }) ERR-EQUIPMENT-NOT-FOUND))
    )
    ;; Check if caller is the renter
    (asserts! (is-eq tx-sender (get renter rental-data)) ERR-NOT-RENTER)
    (asserts! (get is-active rental-data) ERR-RENTAL-ALREADY-ENDED)
    
    ;; Update rental record
    (map-set rentals
      { rental-id: rental-id }
      (merge rental-data { is-active: false, ended-at: (some stacks-block-height) })
    )
    
    ;; Update equipment availability and usage
    (map-set equipment
      { equipment-id: equipment-id }
      (merge equipment-data {
        is-available: true,
        usage-hours: (+ (get usage-hours equipment-data) (get duration-hours rental-data))
      })
    )
    
    (ok true)
  )
)

;; Record maintenance
(define-public (record-maintenance 
  (equipment-id uint)
  (description (string-ascii 200))
  (cost uint)
  (next-maintenance-blocks uint))
  (let 
    (
      (equipment-data (unwrap! (map-get? equipment { equipment-id: equipment-id }) ERR-EQUIPMENT-NOT-FOUND))
      (log-id (get usage-hours equipment-data))
    )
    ;; Check if caller is the owner
    (asserts! (is-eq tx-sender (get owner equipment-data)) ERR-NOT-OWNER)
    
    ;; Record maintenance
    (map-set maintenance-log
      { equipment-id: equipment-id, log-id: log-id }
      {
        performed-at: stacks-block-height,
        description: description,
        cost: cost,
        next-due: (+ stacks-block-height next-maintenance-blocks)
      }
    )
    
    ;; Update equipment maintenance due date
    (map-set equipment
      { equipment-id: equipment-id }
      (merge equipment-data { maintenance-due: (+ stacks-block-height next-maintenance-blocks) })
    )
    
    (ok true)
  )
)

;; Get equipment details
(define-read-only (get-equipment (equipment-id uint))
  (map-get? equipment { equipment-id: equipment-id })
)

;; Get rental details
(define-read-only (get-rental (rental-id uint))
  (map-get? rentals { rental-id: rental-id })
)

;; Get equipment availability
(define-read-only (is-equipment-available (equipment-id uint))
  (match (map-get? equipment { equipment-id: equipment-id })
    equipment-data (and 
      (get is-available equipment-data)
      (> (get maintenance-due equipment-data) stacks-block-height)
    )
    false
  )
)

;; Calculate rental cost
(define-read-only (calculate-rental-cost (equipment-id uint) (duration-hours uint))
  (match (map-get? equipment { equipment-id: equipment-id })
    equipment-data (* (get hourly-rate equipment-data) duration-hours)
    u0
  )
)

;; Get maintenance history
(define-read-only (get-maintenance-record (equipment-id uint) (log-id uint))
  (map-get? maintenance-log { equipment-id: equipment-id, log-id: log-id })
)
