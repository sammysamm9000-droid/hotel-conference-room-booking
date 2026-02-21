;; title: hotel_conference_room_booking
;; version: 1.0.0
;; summary: Smart contract for Hotel Conference Room Booking

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-BOOKED u409)
(define-constant ERR-INVALID-TIME u400)
(define-constant CONTRACT-OWNER tx-sender)

(define-map rooms
  { room-id: uint }
  {
    name: (string-ascii 50),
    capacity: uint,
    price-per-hour: uint,
    owner: principal
  }
)

(define-map bookings
  { booking-id: uint }
  {
    room-id: uint,
    guest: principal,
    start-block: uint,
    end-block: uint,
    total-cost: uint,
    created-at: uint
  }
)

(define-data-var next-room-id uint u1)
(define-data-var next-booking-id uint u1)
(define-data-var total-revenue uint u0)

(define-public (register-room (name (string-ascii 50)) (capacity uint) (price-per-hour uint))
  (let ((room-id (var-get next-room-id)))
    (map-set rooms
      { room-id: room-id }
      {
        name: name,
        capacity: capacity,
        price-per-hour: price-per-hour,
        owner: tx-sender
      }
    )
    (var-set next-room-id (+ room-id u1))
    (ok room-id)
  )
)

(define-public (book-room (room-id uint) (start-block uint) (end-block uint))
  (let (
    (room (map-get? rooms { room-id: room-id }))
    (booking-id (var-get next-booking-id))
    (duration (- end-block start-block))
    (cost (match room
      room-data (* duration (get price-per-hour room-data))
      u0
    ))
  )
    (if (is-none room)
      (err ERR-NOT-FOUND)
      (if (or (>= start-block end-block) (< start-block burn-block-height))
        (err ERR-INVALID-TIME)
        (begin
          (map-set bookings
            { booking-id: booking-id }
            {
              room-id: room-id,
              guest: tx-sender,
              start-block: start-block,
              end-block: end-block,
              total-cost: cost,
              created-at: burn-block-height
            }
          )
          (var-set next-booking-id (+ booking-id u1))
          (var-set total-revenue (+ (var-get total-revenue) cost))
          (ok booking-id)
        )
      )
    )
  )
)

(define-public (cancel-booking (booking-id uint))
  (let ((booking (map-get? bookings { booking-id: booking-id })))
    (if (is-none booking)
      (err ERR-NOT-FOUND)
      (if (not (is-eq tx-sender (get guest (unwrap! booking (err ERR-NOT-FOUND)))))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-delete bookings { booking-id: booking-id })
          (ok true)
        )
      )
    )
  )
)

(define-public (update-room-price (room-id uint) (new-price uint))
  (let ((room (map-get? rooms { room-id: room-id })))
    (if (is-none room)
      (err ERR-NOT-FOUND)
      (if (not (is-eq tx-sender (get owner (unwrap! room (err ERR-NOT-FOUND)))))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set rooms
            { room-id: room-id }
            (merge (unwrap! room (err ERR-NOT-FOUND)) { price-per-hour: new-price })
          )
          (ok true)
        )
      )
    )
  )
)

(define-read-only (get-room-details (room-id uint))
  (map-get? rooms { room-id: room-id })
)

(define-read-only (get-booking-details (booking-id uint))
  (map-get? bookings { booking-id: booking-id })
)

(define-read-only (get-total-revenue)
  (ok (var-get total-revenue))
)
