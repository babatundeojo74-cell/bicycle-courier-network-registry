;; title: bicycle_courier_network_registry
;; version: 1.0.0
;; summary: Smart contract for Bicycle Courier Network Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-REGISTERED u409)
(define-constant ERR-INVALID-RATING u422)
(define-constant CONTRACT-OWNER tx-sender)

(define-map couriers
  { courier-id: principal }
  {
    name: (string-ascii 100),
    phone: (string-ascii 20),
    registered-at: uint,
    active: bool,
    total-deliveries: uint,
    rating: uint
  }
)

(define-map delivery-history
  { delivery-id: uint, courier-id: principal }
  {
    pickup-location: (string-ascii 100),
    dropoff-location: (string-ascii 100),
    completed-at: uint,
    payment-stx: uint
  }
)

(define-map service-areas
  { area-id: uint }
  {
    area-name: (string-ascii 50),
    zone-code: (string-ascii 10),
    active: bool
  }
)

(define-data-var next-delivery-id uint u0)
(define-data-var next-area-id uint u0)
(define-data-var total-couriers uint u0)

(define-public (register-courier (name (string-ascii 100)) (phone (string-ascii 20)))
  (let ((courier tx-sender))
    (if (is-some (map-get? couriers { courier-id: courier }))
      (err ERR-ALREADY-REGISTERED)
      (begin
        (map-set couriers
          { courier-id: courier }
          {
            name: name,
            phone: phone,
            registered-at: burn-block-height,
            active: true,
            total-deliveries: u0,
            rating: u0
          }
        )
        (var-set total-couriers (+ (var-get total-couriers) u1))
        (ok true)
      )
    )
  )
)

(define-public (deactivate-courier (courier-id principal))
  (let ((courier-record (map-get? couriers { courier-id: courier-id })))
    (if (is-none courier-record)
      (err ERR-NOT-FOUND)
      (begin
        (map-set couriers
          { courier-id: courier-id }
          (merge (unwrap-panic courier-record) { active: false })
        )
        (ok true)
      )
    )
  )
)

(define-public (log-delivery (courier-id principal) (pickup (string-ascii 100)) (dropoff (string-ascii 100)) (payment uint))
  (let ((courier-record (map-get? couriers { courier-id: courier-id })) (delivery-id (var-get next-delivery-id)))
    (if (is-none courier-record)
      (err ERR-NOT-FOUND)
      (begin
        (map-set delivery-history
          { delivery-id: delivery-id, courier-id: courier-id }
          {
            pickup-location: pickup,
            dropoff-location: dropoff,
            completed-at: burn-block-height,
            payment-stx: payment
          }
        )
        (map-set couriers
          { courier-id: courier-id }
          (merge (unwrap-panic courier-record) { total-deliveries: (+ (get total-deliveries (unwrap-panic courier-record)) u1) })
        )
        (var-set next-delivery-id (+ delivery-id u1))
        (ok delivery-id)
      )
    )
  )
)

(define-public (rate-courier (courier-id principal) (rating uint))
  (if (or (< rating u1) (> rating u5))
    (err ERR-INVALID-RATING)
    (let ((courier-record (map-get? couriers { courier-id: courier-id })))
      (if (is-none courier-record)
        (err ERR-NOT-FOUND)
        (begin
          (map-set couriers
            { courier-id: courier-id }
            (merge (unwrap-panic courier-record) { rating: rating })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (add-service-area (area-name (string-ascii 50)) (zone-code (string-ascii 10)))
  (let ((area-id (var-get next-area-id)))
    (map-set service-areas
      { area-id: area-id }
      { area-name: area-name, zone-code: zone-code, active: true }
    )
    (var-set next-area-id (+ area-id u1))
    (ok area-id)
  )
)

(define-read-only (get-courier-info (courier-id principal))
  (map-get? couriers { courier-id: courier-id })
)

(define-read-only (get-delivery-record (delivery-id uint) (courier-id principal))
  (map-get? delivery-history { delivery-id: delivery-id, courier-id: courier-id })
)

(define-read-only (get-service-area (area-id uint))
  (map-get? service-areas { area-id: area-id })
)
