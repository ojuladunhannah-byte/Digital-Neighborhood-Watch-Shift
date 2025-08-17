;; Digital Neighborhood Watch Shift Management
;; Core functionality for volunteer shift scheduling and coordination

(define-constant contract-owner tx-sender)
(define-constant err-not-authorized (err u100))
(define-constant err-shift-not-found (err u101))
(define-constant err-shift-taken (err u102))
(define-constant err-invalid-time (err u103))

;; Shift status constants
(define-constant shift-open u0)
(define-constant shift-assigned u1)
(define-constant shift-completed u2)

;; Data structures
(define-map shifts
  { shift-id: uint }
  {
    start-time: uint,
    end-time: uint,
    location: (string-ascii 100),
    volunteer: (optional principal),
    status: uint,
    created-at: uint
  }
)

(define-map volunteer-profiles
  { volunteer: principal }
  {
    name: (string-ascii 50),
    contact: (string-ascii 100),
    total-hours: uint,
    shifts-completed: uint
  }
)

(define-data-var next-shift-id uint u1)

;; Create new patrol shift
(define-public (create-shift (start-time uint) (end-time uint) (location (string-ascii 100)))
  (let ((shift-id (var-get next-shift-id)))
    (asserts! (is-eq tx-sender contract-owner) err-not-authorized)
    (asserts! (> end-time start-time) err-invalid-time)

    (map-set shifts
      { shift-id: shift-id }
      {
        start-time: start-time,
        end-time: end-time,
        location: location,
        volunteer: none,
        status: shift-open,
        created-at: stacks-block-height
      }
    )

    (var-set next-shift-id (+ shift-id u1))
    (ok shift-id)
  )
)

;; Volunteer signup for shift
(define-public (signup-shift (shift-id uint))
  (let ((shift-data (unwrap! (map-get? shifts { shift-id: shift-id }) err-shift-not-found)))
    (asserts! (is-eq (get status shift-data) shift-open) err-shift-taken)

    (map-set shifts
      { shift-id: shift-id }
      (merge shift-data {
        volunteer: (some tx-sender),
        status: shift-assigned
      })
    )
    (ok true)
  )
)

;; Complete shift (volunteer marks as done)
(define-public (complete-shift (shift-id uint))
  (let ((shift-data (unwrap! (map-get? shifts { shift-id: shift-id }) err-shift-not-found)))
    (asserts! (is-eq (some tx-sender) (get volunteer shift-data)) err-not-authorized)
    (asserts! (is-eq (get status shift-data) shift-assigned) err-shift-not-found)

    (map-set shifts
      { shift-id: shift-id }
      (merge shift-data { status: shift-completed })
    )

    ;; Update volunteer stats
    (let ((hours (- (get end-time shift-data) (get start-time shift-data)))
          (current-profile (default-to
            { name: "", contact: "", total-hours: u0, shifts-completed: u0 }
            (map-get? volunteer-profiles { volunteer: tx-sender }))))

      (map-set volunteer-profiles
        { volunteer: tx-sender }
        (merge current-profile {
          total-hours: (+ (get total-hours current-profile) hours),
          shifts-completed: (+ (get shifts-completed current-profile) u1)
        })
      )
    )
    (ok true)
  )
)

;; Register volunteer profile
(define-public (register-volunteer (name (string-ascii 50)) (contact (string-ascii 100)))
  (begin
    (map-set volunteer-profiles
      { volunteer: tx-sender }
      {
        name: name,
        contact: contact,
        total-hours: u0,
        shifts-completed: u0
      }
    )
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-shift (shift-id uint))
  (map-get? shifts { shift-id: shift-id })
)

(define-read-only (get-volunteer-profile (volunteer principal))
  (map-get? volunteer-profiles { volunteer: volunteer })
)

(define-read-only (get-next-shift-id)
  (var-get next-shift-id)
)
