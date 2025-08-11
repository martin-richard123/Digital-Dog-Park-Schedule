;; dog-park-schedule.clar
;; Digital Dog Park coordination system for time slot preferences and compatibility matching

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-INVALID-TIME (err u101))
(define-constant ERR-SLOT-TAKEN (err u102))
(define-constant ERR-DOG-NOT-FOUND (err u103))
(define-constant ERR-INVALID-SIZE (err u104))

;; Dog size categories for compatibility
(define-constant SIZE-SMALL u1)
(define-constant SIZE-MEDIUM u2)
(define-constant SIZE-LARGE u3)

;; Data structures
(define-map dog-profiles
  { owner: principal, dog-id: uint }
  { name: (string-ascii 32), size: uint, friendly: bool }
)

(define-map time-preferences
  principal
  { preferred-hour: uint, backup-hour: uint }
)

(define-map time-slots
  { date: uint, hour: uint }
  { attendees: (list 20 principal), capacity: uint, conditions: (string-ascii 64) }
)

(define-data-var next-dog-id uint u1)

;; Register a dog profile
(define-public (register-dog (name (string-ascii 32)) (size uint) (friendly bool))
  (let ((dog-id (var-get next-dog-id)))
    (asserts! (<= size SIZE-LARGE) ERR-INVALID-SIZE)
    (asserts! (>= size SIZE-SMALL) ERR-INVALID-SIZE)
    (map-set dog-profiles
      { owner: tx-sender, dog-id: dog-id }
      { name: name, size: size, friendly: friendly }
    )
    (var-set next-dog-id (+ dog-id u1))
    (ok dog-id)
  )
)

;; Set time preferences
(define-public (set-time-preference (preferred-hour uint) (backup-hour uint))
  (begin
    (asserts! (and (<= preferred-hour u23) (<= backup-hour u23)) ERR-INVALID-TIME)
    (map-set time-preferences
      tx-sender
      { preferred-hour: preferred-hour, backup-hour: backup-hour }
    )
    (ok true)
  )
)

;; Join a time slot
(define-public (join-slot (date uint) (hour uint))
  (let (
    (current-slot (default-to
      { attendees: (list), capacity: u20, conditions: "" }
      (map-get? time-slots { date: date, hour: hour })
    ))
    (current-attendees (get attendees current-slot))
  )
    (asserts! (<= hour u23) ERR-INVALID-TIME)
    (asserts! (< (len current-attendees) (get capacity current-slot)) ERR-SLOT-TAKEN)
    (asserts! (is-none (index-of current-attendees tx-sender)) ERR-SLOT-TAKEN)

    (map-set time-slots
      { date: date, hour: hour }
      (merge current-slot {
        attendees: (unwrap! (as-max-len? (append current-attendees tx-sender) u20) ERR-SLOT-TAKEN)
      })
    )
    (ok true)
  )
)

;; Update park conditions (owner only)
(define-public (update-conditions (date uint) (hour uint) (conditions (string-ascii 64)))
  (let (
    (current-slot (default-to
      { attendees: (list), capacity: u20, conditions: "" }
      (map-get? time-slots { date: date, hour: hour })
    ))
  )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (map-set time-slots
      { date: date, hour: hour }
      (merge current-slot { conditions: conditions })
    )
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-dog-profile (owner principal) (dog-id uint))
  (map-get? dog-profiles { owner: owner, dog-id: dog-id })
)

(define-read-only (get-time-preferences (owner principal))
  (map-get? time-preferences owner)
)

(define-read-only (get-slot-info (date uint) (hour uint))
  (map-get? time-slots { date: date, hour: hour })
)

(define-read-only (check-compatibility (owner1 principal) (dog1-id uint) (owner2 principal) (dog2-id uint))
  (let (
    (dog1 (unwrap! (get-dog-profile owner1 dog1-id) false))
    (dog2 (unwrap! (get-dog-profile owner2 dog2-id) false))
    (size1 (get size dog1))
    (size2 (get size dog2))
    (friendly1 (get friendly dog1))
    (friendly2 (get friendly dog2))
  )
    (and
      friendly1
      friendly2
      (or
        (is-eq size1 size2)
        (and (is-eq size1 SIZE-SMALL) (is-eq size2 SIZE-MEDIUM))
        (and (is-eq size1 SIZE-MEDIUM) (is-eq size2 SIZE-SMALL))
      )
    )
  )
)
