;; ============================================================================
;; BASIC LAWN CARE SCHEDULER
;; A comprehensive yard work coordination system for busy homeowners
;; ============================================================================

;; Contract: lawn-care-scheduler
;; Description: Main contract handling service booking, seasonal reminders, and equipment tracking

;; ============================================================================
;; CONSTANTS & ERROR CODES
;; ============================================================================

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-SERVICE (err u101))
(define-constant ERR-BOOKING-NOT-FOUND (err u102))
(define-constant ERR-INVALID-DATE (err u103))
(define-constant ERR-EQUIPMENT-NOT-FOUND (err u104))
(define-constant ERR-INSUFFICIENT-PAYMENT (err u105))
(define-constant ERR-SERVICE-ALREADY-COMPLETED (err u106))
(define-constant ERR-INVALID-STATUS (err u107))

;; Service types
(define-constant SERVICE-MOWING u1)
(define-constant SERVICE-TRIMMING u2)
(define-constant SERVICE-FERTILIZING u3)
(define-constant SERVICE-LEAF-REMOVAL u4)
(define-constant SERVICE-SNOW-REMOVAL u5)
(define-constant SERVICE-LANDSCAPING u6)

;; Booking status
(define-constant STATUS-PENDING u1)
(define-constant STATUS-CONFIRMED u2)
(define-constant STATUS-IN-PROGRESS u3)
(define-constant STATUS-COMPLETED u4)
(define-constant STATUS-CANCELLED u5)

;; Seasons for reminders
(define-constant SEASON-SPRING u1)
(define-constant SEASON-SUMMER u2)
(define-constant SEASON-FALL u3)
(define-constant SEASON-WINTER u4)

;; ============================================================================
;; DATA STRUCTURES
;; ============================================================================

;; Service booking structure
(define-map service-bookings
  { booking-id: uint }
  {
    homeowner: principal,
    service-type: uint,
    service-provider: (optional principal),
    scheduled-date: uint,
    estimated-duration: uint,
    price: uint,
    status: uint,
    notes: (string-utf8 500),
    created-at: uint,
    completed-at: (optional uint)
  }
)

;; Equipment tracking
(define-map equipment-inventory
  { equipment-id: uint }
  {
    owner: principal,
    equipment-type: (string-utf8 100),
    brand: (string-utf8 100),
    model: (string-utf8 100),
    purchase-date: uint,
    last-maintenance: (optional uint),
    next-maintenance: (optional uint),
    condition: uint, ;; 1-5 scale
    notes: (string-utf8 300)
  }
)

;; Seasonal reminders
(define-map seasonal-reminders
  { homeowner: principal, season: uint }
  {
    reminder-text: (string-utf8 500),
    services-needed: (list 10 uint),
    target-month: uint,
    is-active: bool,
    created-at: uint
  }
)

;; Service provider profiles
(define-map service-providers
  { provider: principal }
  {
    name: (string-utf8 100),
    services-offered: (list 10 uint),
    hourly-rate: uint,
    rating: uint, ;; 1-5 scale
    total-jobs: uint,
    is-verified: bool,
    contact-info: (string-utf8 200)
  }
)

;; Counters for unique IDs
(define-data-var next-booking-id uint u1)
(define-data-var next-equipment-id uint u1)

;; Contract statistics
(define-data-var total-bookings uint u0)
(define-data-var total-completed-services uint u0)

;; ============================================================================
;; PRIVATE FUNCTIONS
;; ============================================================================

(define-private (is-valid-service-type (service-type uint))
  (and
    (>= service-type SERVICE-MOWING)
    (<= service-type SERVICE-LANDSCAPING)
  )
)

(define-private (is-valid-status (status uint))
  (and
    (>= status STATUS-PENDING)
    (<= status STATUS-CANCELLED)
  )
)

(define-private (is-valid-season (season uint))
  (and
    (>= season SEASON-SPRING)
    (<= season SEASON-WINTER)
  )
)

(define-private (calculate-service-price (service-type uint) (duration uint) (provider-rate uint))
  (* duration provider-rate)
)

(define-private (get-current-season (current-block uint))
  ;; Simple season calculation based on block height
  ;; In production, this would use actual calendar dates
  (let ((season-cycle (mod current-block u52560))) ;; ~1 year in blocks
    (if (< season-cycle u13140)
      SEASON-SPRING
      (if (< season-cycle u26280)
        SEASON-SUMMER
        (if (< season-cycle u39420)
          SEASON-FALL
          SEASON-WINTER
        )
      )
    )
  )
)

;; ============================================================================
;; PUBLIC FUNCTIONS - SERVICE BOOKING
;; ============================================================================

(define-public (create-service-booking
  (service-type uint)
  (scheduled-date uint)
  (estimated-duration uint)
  (notes (string-utf8 500))
)
  (let (
    (booking-id (var-get next-booking-id))
    (current-block stacks-block-height)
  )
    (asserts! (is-valid-service-type service-type) ERR-INVALID-SERVICE)
    (asserts! (> scheduled-date current-block) ERR-INVALID-DATE)

    (map-set service-bookings
      { booking-id: booking-id }
      {
        homeowner: tx-sender,
        service-type: service-type,
        service-provider: none,
        scheduled-date: scheduled-date,
        estimated-duration: estimated-duration,
        price: u0, ;; Will be set when provider accepts
        status: STATUS-PENDING,
        notes: notes,
        created-at: current-block,
        completed-at: none
      }
    )

    (var-set next-booking-id (+ booking-id u1))
    (var-set total-bookings (+ (var-get total-bookings) u1))

    (ok booking-id)
  )
)

(define-public (accept-booking
  (booking-id uint)
  (hourly-rate uint)
)
  (let (
    (booking (unwrap! (map-get? service-bookings { booking-id: booking-id }) ERR-BOOKING-NOT-FOUND))
    (provider-profile (map-get? service-providers { provider: tx-sender }))
  )
    (asserts! (is-eq (get status booking) STATUS-PENDING) ERR-INVALID-STATUS)
    (asserts! (is-some provider-profile) ERR-NOT-AUTHORIZED)

    (let (
      (calculated-price (calculate-service-price
        (get service-type booking)
        (get estimated-duration booking)
        hourly-rate
      ))
    )
      (map-set service-bookings
        { booking-id: booking-id }
        (merge booking {
          service-provider: (some tx-sender),
          price: calculated-price,
          status: STATUS-CONFIRMED
        })
      )

      ;; Update provider statistics
      (match provider-profile
        profile (map-set service-providers
          { provider: tx-sender }
          (merge profile {
            total-jobs: (+ (get total-jobs profile) u1)
          })
        )
        true ;; Provider not found case handled above
      )

      (ok calculated-price)
    )
  )
)

(define-public (update-booking-status
  (booking-id uint)
  (new-status uint)
)
  (let (
    (booking (unwrap! (map-get? service-bookings { booking-id: booking-id }) ERR-BOOKING-NOT-FOUND))
  )
    (asserts! (is-valid-status new-status) ERR-INVALID-STATUS)
    (asserts!
      (or
        (is-eq tx-sender (get homeowner booking))
        (is-eq (some tx-sender) (get service-provider booking))
      )
      ERR-NOT-AUTHORIZED
    )

    (let (
      (updated-booking
        (if (is-eq new-status STATUS-COMPLETED)
          (merge booking {
            status: new-status,
            completed-at: (some stacks-block-height)
          })
          (merge booking { status: new-status })
        )
      )
    )
      (map-set service-bookings { booking-id: booking-id } updated-booking)

      ;; Update statistics if completed
      (if (is-eq new-status STATUS-COMPLETED)
        (var-set total-completed-services (+ (var-get total-completed-services) u1))
        true
      )

      (ok true)
    )
  )
)

;; ============================================================================
;; PUBLIC FUNCTIONS - EQUIPMENT TRACKING
;; ============================================================================

(define-public (add-equipment
  (equipment-type (string-utf8 100))
  (brand (string-utf8 100))
  (model (string-utf8 100))
  (purchase-date uint)
  (condition uint)
  (notes (string-utf8 300))
)
  (let (
    (equipment-id (var-get next-equipment-id))
  )
    (asserts! (and (>= condition u1) (<= condition u5)) ERR-INVALID-SERVICE)

    (map-set equipment-inventory
      { equipment-id: equipment-id }
      {
        owner: tx-sender,
        equipment-type: equipment-type,
        brand: brand,
        model: model,
        purchase-date: purchase-date,
        last-maintenance: none,
        next-maintenance: none,
        condition: condition,
        notes: notes
      }
    )

    (var-set next-equipment-id (+ equipment-id u1))
    (ok equipment-id)
  )
)

(define-public (update-equipment-maintenance
  (equipment-id uint)
  (maintenance-date uint)
  (next-maintenance-date (optional uint))
  (new-condition uint)
)
  (let (
    (equipment (unwrap! (map-get? equipment-inventory { equipment-id: equipment-id }) ERR-EQUIPMENT-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender (get owner equipment)) ERR-NOT-AUTHORIZED)
    (asserts! (and (>= new-condition u1) (<= new-condition u5)) ERR-INVALID-SERVICE)

    (map-set equipment-inventory
      { equipment-id: equipment-id }
      (merge equipment {
        last-maintenance: (some maintenance-date),
        next-maintenance: next-maintenance-date,
        condition: new-condition
      })
    )

    (ok true)
  )
)

;; ============================================================================
;; PUBLIC FUNCTIONS - SEASONAL REMINDERS
;; ============================================================================

(define-public (set-seasonal-reminder
  (season uint)
  (reminder-text (string-utf8 500))
  (services-needed (list 10 uint))
  (target-month uint)
)
  (begin
    (asserts! (is-valid-season season) ERR-INVALID-SERVICE)
    (asserts! (and (>= target-month u1) (<= target-month u12)) ERR-INVALID-DATE)

    (map-set seasonal-reminders
      { homeowner: tx-sender, season: season }
      {
        reminder-text: reminder-text,
        services-needed: services-needed,
        target-month: target-month,
        is-active: true,
        created-at: stacks-block-height
      }
    )

    (ok true)
  )
)

(define-public (register-service-provider
  (name (string-utf8 100))
  (services-offered (list 10 uint))
  (hourly-rate uint)
  (contact-info (string-utf8 200))
)
  (begin
    (map-set service-providers
      { provider: tx-sender }
      {
        name: name,
        services-offered: services-offered,
        hourly-rate: hourly-rate,
        rating: u5, ;; Default rating
        total-jobs: u0,
        is-verified: false,
        contact-info: contact-info
      }
    )

    (ok true)
  )
)

;; ============================================================================
;; READ-ONLY FUNCTIONS
;; ============================================================================

(define-read-only (get-booking (booking-id uint))
  (map-get? service-bookings { booking-id: booking-id })
)

(define-read-only (get-equipment (equipment-id uint))
  (map-get? equipment-inventory { equipment-id: equipment-id })
)

(define-read-only (get-seasonal-reminder (homeowner principal) (season uint))
  (map-get? seasonal-reminders { homeowner: homeowner, season: season })
)

(define-read-only (get-service-provider (provider principal))
  (map-get? service-providers { provider: provider })
)

(define-read-only (get-current-seasonal-reminder (homeowner principal))
  (let (
    (current-season (get-current-season stacks-block-height))
  )
    (map-get? seasonal-reminders { homeowner: homeowner, season: current-season })
  )
)

(define-read-only (get-homeowner-bookings-count (homeowner principal))
  ;; In a full implementation, this would iterate through bookings
  ;; For now, returns a placeholder
  (ok u0)
)

(define-read-only (get-contract-stats)
  {
    total-bookings: (var-get total-bookings),
    total-completed: (var-get total-completed-services),
    next-booking-id: (var-get next-booking-id),
    next-equipment-id: (var-get next-equipment-id)
  }
)

;; ============================================================================
;; ADMIN FUNCTIONS
;; ============================================================================

(define-public (verify-service-provider (provider principal))
  (let (
    (provider-profile (unwrap! (map-get? service-providers { provider: provider }) ERR-NOT-AUTHORIZED))
  )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)

    (map-set service-providers
      { provider: provider }
      (merge provider-profile { is-verified: true })
    )

    (ok true)
  )
)

;; ============================================================================
;; INITIALIZATION
;; ============================================================================

;; Contract is ready for deployment
;; Initial state is set through define-data-var declarations above
