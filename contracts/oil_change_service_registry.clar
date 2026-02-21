;; title: oil_change_service_registry
;; version: 1.0.0
;; summary: Smart contract for Oil Change Service Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-SERVICE-FULL u503)

(define-map services
  { service-id: uint }
  {
    owner: principal,
    name: (string-ascii 50),
    location: (string-ascii 100),
    price-cents: uint,
    max-appointments: uint,
    current-appointments: uint,
    created-at: uint,
    active: bool
  }
)

(define-map appointments
  { appointment-id: uint }
  {
    service-id: uint,
    customer: principal,
    scheduled-block: uint,
    completed: bool,
    created-at: uint
  }
)

(define-map service-ratings
  { service-id: uint, customer: principal }
  {
    rating: uint,
    review: (string-ascii 200),
    rated-at: uint
  }
)

(define-data-var next-service-id uint u1)
(define-data-var next-appointment-id uint u1)

(define-public (register-service (name (string-ascii 50)) (location (string-ascii 100)) (price-cents uint) (max-appointments uint))
  (let
    ((service-id (var-get next-service-id)))
    (if (or (is-eq name "") (is-eq location ""))
      (err ERR-INVALID-INPUT)
      (begin
        (map-set services
          { service-id: service-id }
          {
            owner: tx-sender,
            name: name,
            location: location,
            price-cents: price-cents,
            max-appointments: max-appointments,
            current-appointments: u0,
            created-at: burn-block-height,
            active: true
          }
        )
        (var-set next-service-id (+ service-id u1))
        (ok service-id)
      )
    )
  )
)

(define-public (book-appointment (service-id uint) (scheduled-block uint))
  (let
    ((service (map-get? services { service-id: service-id }))
     (appointment-id (var-get next-appointment-id)))
    (match service
      service-data
      (if (>= (get current-appointments service-data) (get max-appointments service-data))
        (err ERR-SERVICE-FULL)
        (begin
          (map-set appointments
            { appointment-id: appointment-id }
            {
              service-id: service-id,
              customer: tx-sender,
              scheduled-block: scheduled-block,
              completed: false,
              created-at: burn-block-height
            }
          )
          (map-set services
            { service-id: service-id }
            (merge service-data { current-appointments: (+ (get current-appointments service-data) u1) })
          )
          (var-set next-appointment-id (+ appointment-id u1))
          (ok appointment-id)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (complete-appointment (appointment-id uint))
  (let
    ((appointment (map-get? appointments { appointment-id: appointment-id })))
    (match appointment
      appt-data
      (let
        ((service (map-get? services { service-id: (get service-id appt-data) })))
        (match service
          service-data
          (if (not (is-eq tx-sender (get owner service-data)))
            (err ERR-UNAUTHORIZED)
            (begin
              (map-set appointments
                { appointment-id: appointment-id }
                (merge appt-data { completed: true })
              )
              (ok true)
            )
          )
          (err ERR-NOT-FOUND)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (rate-service (service-id uint) (rating uint) (review (string-ascii 200)))
  (if (or (> rating u5) (is-eq rating u0))
    (err ERR-INVALID-INPUT)
    (begin
      (map-set service-ratings
        { service-id: service-id, customer: tx-sender }
        {
          rating: rating,
          review: review,
          rated-at: burn-block-height
        }
      )
      (ok true)
    )
  )
)

(define-public (deactivate-service (service-id uint))
  (let
    ((service (map-get? services { service-id: service-id })))
    (match service
      service-data
      (if (not (is-eq tx-sender (get owner service-data)))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set services
            { service-id: service-id }
            (merge service-data { active: false })
          )
          (ok true)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-service (service-id uint))
  (map-get? services { service-id: service-id })
)

(define-read-only (get-appointment (appointment-id uint))
  (map-get? appointments { appointment-id: appointment-id })
)

(define-read-only (get-service-rating (service-id uint) (customer principal))
  (map-get? service-ratings { service-id: service-id, customer: customer })
)
