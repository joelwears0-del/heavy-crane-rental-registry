;; title: heavy_crane_rental_registry
;; version: 1.0.0
;; summary: Smart contract for Heavy Crane Rental Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-RENTAL u422)
(define-constant ERR-ALREADY-RENTED u409)
(define-constant ERR-INVALID-DATE u400)

(define-data-var next-rental-id uint u1)
(define-data-var registry-owner principal tx-sender)

(define-map cranes
  { crane-id: uint }
  {
    owner: principal,
    model: (string-ascii 50),
    capacity-tons: uint,
    hourly-rate: uint,
    available: bool,
    created-at: uint
  }
)

(define-map rentals
  { rental-id: uint }
  {
    crane-id: uint,
    renter: principal,
    start-block: uint,
    end-block: uint,
    total-cost: uint,
    status: (string-ascii 20)
  }
)

(define-map crane-rentals
  { crane-id: uint }
  { active-rental-id: uint }
)

(define-public (register-crane (model (string-ascii 50)) (capacity uint) (rate uint))
  (let ((crane-id (var-get next-rental-id)))
    (map-set cranes
      { crane-id: crane-id }
      {
        owner: tx-sender,
        model: model,
        capacity-tons: capacity,
        hourly-rate: rate,
        available: true,
        created-at: burn-block-height
      }
    )
    (var-set next-rental-id (+ crane-id u1))
    (ok crane-id)
  )
)

(define-public (rent-crane (crane-id uint) (duration-blocks uint))
  (let (
    (crane (map-get? cranes { crane-id: crane-id }))
    (rental-id (var-get next-rental-id))
    (cost (match crane
      crane-data (ok (* (get hourly-rate crane-data) duration-blocks))
      (err ERR-NOT-FOUND)
    ))
  )
    (match crane
      crane-data
      (if (get available crane-data)
        (begin
          (map-set rentals
            { rental-id: rental-id }
            {
              crane-id: crane-id,
              renter: tx-sender,
              start-block: burn-block-height,
              end-block: (+ burn-block-height duration-blocks),
              total-cost: (match cost
                c c
                err-val u0
              ),
              status: "active"
            }
          )
          (map-set crane-rentals
            { crane-id: crane-id }
            { active-rental-id: rental-id }
          )
          (map-set cranes
            { crane-id: crane-id }
            (merge crane-data { available: false })
          )
          (var-set next-rental-id (+ rental-id u1))
          (ok rental-id)
        )
        (err ERR-ALREADY-RENTED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (return-crane (rental-id uint))
  (let ((rental (map-get? rentals { rental-id: rental-id })))
    (match rental
      rental-data
      (if (is-eq (get renter rental-data) tx-sender)
        (begin
          (map-set rentals
            { rental-id: rental-id }
            (merge rental-data { status: "completed" })
          )
          (map-set cranes
            { crane-id: (get crane-id rental-data) }
            (merge (default-to
              { owner: tx-sender, model: "", capacity-tons: u0, hourly-rate: u0, available: true, created-at: burn-block-height }
              (map-get? cranes { crane-id: (get crane-id rental-data) })
            ) { available: true })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-crane-info (crane-id uint))
  (map-get? cranes { crane-id: crane-id })
)

(define-read-only (get-rental-info (rental-id uint))
  (map-get? rentals { rental-id: rental-id })
)

(define-read-only (is-crane-available (crane-id uint))
  (match (map-get? cranes { crane-id: crane-id })
    crane-data (ok (get available crane-data))
    (err ERR-NOT-FOUND)
  )
)
