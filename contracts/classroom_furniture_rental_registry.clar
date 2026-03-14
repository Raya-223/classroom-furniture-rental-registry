;; title: classroom_furniture_rental_registry
;; version: 1.0.0
;; summary: Smart contract for Classroom Furniture Rental Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-RENTAL u400)
(define-constant ERR-ALREADY-RENTED u409)
(define-constant ERR-NOT-AVAILABLE u422)

(define-data-var rental-counter uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map furniture { id: uint } {
  name: (string-ascii 50),
  category: (string-ascii 30),
  quantity: uint,
  price-per-day: uint,
  available: uint,
  created-at: uint
})

(define-map rentals { rental-id: uint } {
  furniture-id: uint,
  renter: principal,
  rental-days: uint,
  total-cost: uint,
  start-block: uint,
  status: (string-ascii 20)
})

(define-map renter-history { renter: principal, rental-id: uint } {
  furniture-id: uint,
  rental-days: uint,
  completed-at: uint
})

(define-public (register-furniture (name (string-ascii 50)) (category (string-ascii 30)) (quantity uint) (price-per-day uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (asserts! (> quantity u0) (err ERR-INVALID-RENTAL))
    (map-set furniture { id: (var-get rental-counter) } {
      name: name,
      category: category,
      quantity: quantity,
      price-per-day: price-per-day,
      available: quantity,
      created-at: burn-block-height
    })
    (var-set rental-counter (+ (var-get rental-counter) u1))
    (ok (- (var-get rental-counter) u1))
  )
)

(define-public (rent-furniture (furniture-id uint) (rental-days uint))
  (let ((furniture-item (map-get? furniture { id: furniture-id })))
    (match furniture-item
      f (begin
          (asserts! (> (get available f) u0) (err ERR-NOT-AVAILABLE))
          (asserts! (> rental-days u0) (err ERR-INVALID-RENTAL))
          (let ((cost (* (get price-per-day f) rental-days)))
            (map-set rentals { rental-id: (var-get rental-counter) } {
              furniture-id: furniture-id,
              renter: tx-sender,
              rental-days: rental-days,
              total-cost: cost,
              start-block: burn-block-height,
              status: "active"
            })
            (map-set furniture { id: furniture-id } (merge f { available: (- (get available f) u1) }))
            (var-set rental-counter (+ (var-get rental-counter) u1))
            (ok (- (var-get rental-counter) u1))
          )
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (return-furniture (rental-id uint))
  (let ((rental (map-get? rentals { rental-id: rental-id })))
    (match rental
      r (begin
          (asserts! (is-eq (get renter r) tx-sender) (err ERR-UNAUTHORIZED))
          (asserts! (is-eq (get status r) "active") (err ERR-INVALID-RENTAL))
          (let ((furniture-item (map-get? furniture { id: (get furniture-id r) })))
            (match furniture-item
              f (begin
                  (map-set rentals { rental-id: rental-id } (merge r { status: "returned" }))
                  (map-set furniture { id: (get furniture-id r) } (merge f { available: (+ (get available f) u1) }))
                  (map-set renter-history { renter: tx-sender, rental-id: rental-id } {
                    furniture-id: (get furniture-id r),
                    rental-days: (get rental-days r),
                    completed-at: burn-block-height
                  })
                  (ok true)
                )
              (err ERR-NOT-FOUND)
            )
          )
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-furniture-details (furniture-id uint))
  (map-get? furniture { id: furniture-id })
)

(define-read-only (get-rental-status (rental-id uint))
  (map-get? rentals { rental-id: rental-id })
)

(define-read-only (get-available-quantity (furniture-id uint))
  (let ((furniture-item (map-get? furniture { id: furniture-id })))
    (match furniture-item
      f (ok (get available f))
      (err ERR-NOT-FOUND)
    )
  )
)
