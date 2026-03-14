;; title: coastal_resort_marina_registry
;; version: 1.0.0
;; summary: Smart contract for Coastal Resort Marina Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)
(define-constant CONTRACT-OWNER tx-sender)

(define-map marinas
  { marina-id: uint }
  {
    name: (string-ascii 100),
    owner: principal,
    location: (string-ascii 150),
    total-berths: uint,
    available-berths: uint,
    daily-rate: uint,
    created-at: uint,
    active: bool
  }
)

(define-map berth-reservations
  { reservation-id: uint }
  {
    marina-id: uint,
    renter: principal,
    berth-number: uint,
    check-in: uint,
    check-out: uint,
    total-cost: uint,
    status: (string-ascii 20)
  }
)

(define-map marina-owners
  { owner: principal }
  {
    marina-count: uint,
    registration-date: uint
  }
)

(define-data-var next-marina-id uint u1)
(define-data-var next-reservation-id uint u1)
(define-data-var total-registered-marinas uint u0)

(define-public (register-marina
  (name (string-ascii 100))
  (location (string-ascii 150))
  (total-berths uint)
  (daily-rate uint)
)
  (let
    (
      (marina-id (var-get next-marina-id))
      (owner-info (map-get? marina-owners { owner: tx-sender }))
    )
    (map-set marinas
      { marina-id: marina-id }
      {
        name: name,
        owner: tx-sender,
        location: location,
        total-berths: total-berths,
        available-berths: total-berths,
        daily-rate: daily-rate,
        created-at: burn-block-height,
        active: true
      }
    )
    (match owner-info
      existing-owner
      (map-set marina-owners
        { owner: tx-sender }
        {
          marina-count: (+ (get marina-count existing-owner) u1),
          registration-date: (get registration-date existing-owner)
        }
      )
      (map-set marina-owners
        { owner: tx-sender }
        {
          marina-count: u1,
          registration-date: burn-block-height
        }
      )
    )
    (var-set next-marina-id (+ marina-id u1))
    (var-set total-registered-marinas (+ (var-get total-registered-marinas) u1))
    (ok marina-id)
  )
)

(define-public (reserve-berth
  (marina-id uint)
  (berth-number uint)
  (check-in uint)
  (check-out uint)
)
  (let
    (
      (marina (map-get? marinas { marina-id: marina-id }))
      (reservation-id (var-get next-reservation-id))
      (duration (- check-out check-in))
      (total-cost (* duration (get daily-rate (unwrap! marina (err ERR-NOT-FOUND)))))
    )
    (if (> duration u0)
      (let ((updated-marina (unwrap! marina (err ERR-NOT-FOUND))))
        (if (> (get available-berths updated-marina) u0)
          (begin
            (map-set berth-reservations
              { reservation-id: reservation-id }
              {
                marina-id: marina-id,
                renter: tx-sender,
                berth-number: berth-number,
                check-in: check-in,
                check-out: check-out,
                total-cost: total-cost,
                status: "active"
              }
            )
            (map-set marinas
              { marina-id: marina-id }
              (merge updated-marina { available-berths: (- (get available-berths updated-marina) u1) })
            )
            (var-set next-reservation-id (+ reservation-id u1))
            (ok reservation-id)
          )
          (err ERR-NOT-FOUND)
        )
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (cancel-reservation (reservation-id uint))
  (let
    (
      (reservation (map-get? berth-reservations { reservation-id: reservation-id }))
      (marina-id (get marina-id (unwrap! reservation (err ERR-NOT-FOUND))))
      (marina (map-get? marinas { marina-id: marina-id }))
    )
    (if (is-eq tx-sender (get renter (unwrap! reservation (err ERR-UNAUTHORIZED))))
      (begin
        (map-set berth-reservations
          { reservation-id: reservation-id }
          (merge (unwrap! reservation (err ERR-NOT-FOUND)) { status: "cancelled" })
        )
        (map-set marinas
          { marina-id: marina-id }
          (merge (unwrap! marina (err ERR-NOT-FOUND)) { available-berths: (+ (get available-berths (unwrap! marina (err ERR-NOT-FOUND))) u1) })
        )
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)

(define-public (deactivate-marina (marina-id uint))
  (let
    (
      (marina (unwrap! (map-get? marinas { marina-id: marina-id }) (err ERR-NOT-FOUND)))
    )
    (if (is-eq tx-sender (get owner marina))
      (begin
        (map-set marinas
          { marina-id: marina-id }
          (merge marina { active: false })
        )
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)

(define-read-only (get-marina-info (marina-id uint))
  (ok (map-get? marinas { marina-id: marina-id }))
)

(define-read-only (get-reservation-details (reservation-id uint))
  (ok (map-get? berth-reservations { reservation-id: reservation-id }))
)

(define-read-only (get-owner-marina-count (owner principal))
  (ok (map-get? marina-owners { owner: owner }))
)
