;; title: gym_equipment_rental_registry
;; version: 1.0.0
;; summary: Smart contract for Gym Equipment Rental Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-ALREADY-RENTED u409)
(define-constant ERR-INVALID-DURATION u400)
(define-constant ERR-NOT-OWNER u401)

(define-data-var contract-owner principal tx-sender)
(define-data-var equipment-counter uint u0)
(define-data-var rental-counter uint u0)

(define-map equipment
  { equipment-id: uint }
  {
    name: (string-ascii 100),
    owner: principal,
    category: (string-ascii 50),
    hourly-rate: uint,
    available: bool,
    created-at: uint
  }
)

(define-map rentals
  { rental-id: uint }
  {
    equipment-id: uint,
    renter: principal,
    start-block: uint,
    duration-hours: uint,
    total-cost: uint,
    status: (string-ascii 20)
  }
)

(define-map equipment-rentals
  { equipment-id: uint }
  { current-rental-id: uint }
)

(define-public (register-equipment (name (string-ascii 100)) (category (string-ascii 50)) (hourly-rate uint))
  (let ((equipment-id (var-get equipment-counter)))
    (map-set equipment
      { equipment-id: equipment-id }
      {
        name: name,
        owner: tx-sender,
        category: category,
        hourly-rate: hourly-rate,
        available: true,
        created-at: burn-block-height
      }
    )
    (var-set equipment-counter (+ equipment-id u1))
    (ok equipment-id)
  )
)

(define-public (rent-equipment (equipment-id uint) (duration-hours uint))
  (let (
    (equipment-data (map-get? equipment { equipment-id: equipment-id }))
    (rental-id (var-get rental-counter))
  )
    (match equipment-data
      eq-data
      (if (and (get available eq-data) (> duration-hours u0))
        (let ((total-cost (* (get hourly-rate eq-data) duration-hours)))
          (map-set rentals
            { rental-id: rental-id }
            {
              equipment-id: equipment-id,
              renter: tx-sender,
              start-block: burn-block-height,
              duration-hours: duration-hours,
              total-cost: total-cost,
              status: "active"
            }
          )
          (map-set equipment
            { equipment-id: equipment-id }
            (merge eq-data { available: false })
          )
          (map-set equipment-rentals
            { equipment-id: equipment-id }
            { current-rental-id: rental-id }
          )
          (var-set rental-counter (+ rental-id u1))
          (ok rental-id)
        )
        (if (not (get available eq-data))
          (err ERR-ALREADY-RENTED)
          (err ERR-INVALID-DURATION)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (return-equipment (equipment-id uint))
  (let (
    (rental-info (map-get? equipment-rentals { equipment-id: equipment-id }))
    (equipment-data (map-get? equipment { equipment-id: equipment-id }))
  )
    (match rental-info
      rental-data
      (let ((rental (map-get? rentals { rental-id: (get current-rental-id rental-data) })))
        (match rental
          rental-details
          (if (is-eq (get renter rental-details) tx-sender)
            (begin
              (map-set rentals
                { rental-id: (get current-rental-id rental-data) }
                (merge rental-details { status: "completed" })
              )
              (map-set equipment
                { equipment-id: equipment-id }
                (merge (unwrap-panic equipment-data) { available: true })
              )
              (ok true)
            )
            (err ERR-UNAUTHORIZED)
          )
          (err ERR-NOT-FOUND)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-equipment (equipment-id uint))
  (map-get? equipment { equipment-id: equipment-id })
)

(define-read-only (get-rental (rental-id uint))
  (map-get? rentals { rental-id: rental-id })
)

(define-read-only (get-equipment-availability (equipment-id uint))
  (let ((equipment-data (map-get? equipment { equipment-id: equipment-id })))
    (match equipment-data
      eq-data (ok (get available eq-data))
      (err ERR-NOT-FOUND)
    )
  )
)
