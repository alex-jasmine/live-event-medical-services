(define-constant ERR-UNAUTHORIZED (err u1))
(define-constant ERR-INVALID-STAFF (err u2))
(define-constant ERR-INSUFFICIENT-BALANCE (err u3))
(define-constant ERR-EVENT-NOT-FOUND (err u4))
(define-constant ERR-INVALID-SHIFT (err u5))

(define-data-var contract-owner principal tx-sender)
(define-data-var event-counter { count: uint } { count: u0 })
(define-data-var staff-counter { count: uint } { count: u0 })

(define-map events
  { event-id: uint }
  {
    organizer: principal,
    event-name: (string-ascii 128),
    event-date: uint,
    location: (string-ascii 256),
    required-staff: uint,
    allocated-budget: uint,
    active: bool
  }
)

(define-map staffing-records
  { staff-id: uint }
  {
    event-id: uint,
    provider: principal,
    role: (string-ascii 64),
    shift-hours: uint,
    hourly-rate: uint,
    status: (string-ascii 32),
    assigned-block: uint
  }
)

(define-map event-staff-count
  { event-id: uint }
  { assigned: uint }
)

(define-public (create-event (event-name (string-ascii 128)) (event-date uint) (location (string-ascii 256)) (required-staff uint) (budget uint))
  (let ((event-id (+ (get count (var-get event-counter)) u1)))
    (var-set event-counter { count: event-id })
    (map-set events
      { event-id: event-id }
      {
        organizer: tx-sender,
        event-name: event-name,
        event-date: event-date,
        location: location,
        required-staff: required-staff,
        allocated-budget: budget,
        active: true
      }
    )
    (map-set event-staff-count { event-id: event-id } { assigned: u0 })
    (ok event-id)
  )
)

(define-public (assign-medical-staff (event-id uint) (role (string-ascii 64)) (shift-hours uint) (hourly-rate uint))
  (let ((event (unwrap! (map-get? events { event-id: event-id }) ERR-EVENT-NOT-FOUND))
        (current-count (default-to { assigned: u0 } (map-get? event-staff-count { event-id: event-id }))))
    (if (and (get active event) (<= shift-hours u24) (> shift-hours u0))
      (if (< (get assigned current-count) (get required-staff event))
        (let ((staff-id (+ (get count (var-get staff-counter)) u1))
              (total-cost (* shift-hours hourly-rate)))
          (if (<= total-cost (get allocated-budget event))
            (begin
              (var-set staff-counter { count: staff-id })
              (map-set staffing-records
                { staff-id: staff-id }
                {
                  event-id: event-id,
                  provider: tx-sender,
                  role: role,
                  shift-hours: shift-hours,
                  hourly-rate: hourly-rate,
                  status: "assigned",
                  assigned-block: burn-block-height
                }
              )
              (map-set event-staff-count
                { event-id: event-id }
                { assigned: (+ (get assigned current-count) u1) }
              )
              (ok staff-id)
            )
            ERR-INSUFFICIENT-BALANCE
          )
        )
        ERR-INVALID-STAFF
      )
      ERR-INVALID-SHIFT
    )
  )
)

(define-public (update-staff-status (staff-id uint) (new-status (string-ascii 32)))
  (let ((record (unwrap! (map-get? staffing-records { staff-id: staff-id }) ERR-INVALID-STAFF)))
    (if (is-eq (get provider record) tx-sender)
      (begin
        (map-set staffing-records
          { staff-id: staff-id }
          (merge record { status: new-status })
        )
        (ok true)
      )
      ERR-UNAUTHORIZED
    )
  )
)

(define-public (close-event (event-id uint))
  (let ((event (unwrap! (map-get? events { event-id: event-id }) ERR-EVENT-NOT-FOUND)))
    (if (is-eq (get organizer event) tx-sender)
      (begin
        (map-set events
          { event-id: event-id }
          (merge event { active: false })
        )
        (ok true)
      )
      ERR-UNAUTHORIZED
    )
  )
)

(define-read-only (get-event (event-id uint))
  (map-get? events { event-id: event-id })
)

(define-read-only (get-staff-record (staff-id uint))
  (map-get? staffing-records { staff-id: staff-id })
)

(define-read-only (get-event-staffing-count (event-id uint))
  (map-get? event-staff-count { event-id: event-id })
)

