;; title: employee_relocation_service_registry
;; version: 1.0.0
;; summary: Smart contract for Employee Relocation Service Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-SERVICE-INACTIVE u403)

(define-data-var next-service-id uint u1)
(define-data-var contract-owner principal tx-sender)

(define-map services
  { service-id: uint }
  {
    provider-name: (string-ascii 100),
    owner: principal,
    service-type: (string-ascii 50),
    location: (string-ascii 100),
    rating: uint,
    active: bool,
    created-at: uint,
    fee-basis-points: uint
  }
)

(define-map service-reviews
  { service-id: uint, reviewer: principal }
  {
    rating: uint,
    comment: (string-ascii 200),
    reviewed-at: uint
  }
)

(define-map relocations
  { relocation-id: uint }
  {
    employee: principal,
    service-id: uint,
    origin: (string-ascii 100),
    destination: (string-ascii 100),
    status: (string-ascii 20),
    initiated-at: uint
  }
)

(define-data-var next-relocation-id uint u1)

(define-public (register-service (provider-name (string-ascii 100)) (service-type (string-ascii 50)) (location (string-ascii 100)) (fee-basis-points uint))
  (let ((service-id (var-get next-service-id)))
    (if (> (len provider-name) u0)
      (begin
        (map-set services
          { service-id: service-id }
          {
            provider-name: provider-name,
            owner: tx-sender,
            service-type: service-type,
            location: location,
            rating: u0,
            active: true,
            created-at: burn-block-height,
            fee-basis-points: fee-basis-points
          }
        )
        (var-set next-service-id (+ service-id u1))
        (ok service-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (update-service-status (service-id uint) (active bool))
  (let ((service (map-get? services { service-id: service-id })))
    (match service
      service-data
        (if (is-eq (get owner service-data) tx-sender)
          (begin
            (map-set services
              { service-id: service-id }
              (merge service-data { active: active })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (review-service (service-id uint) (rating uint) (comment (string-ascii 200)))
  (let ((service (map-get? services { service-id: service-id })))
    (match service
      service-data
        (if (and (get active service-data) (<= rating u5))
          (begin
            (map-set service-reviews
              { service-id: service-id, reviewer: tx-sender }
              {
                rating: rating,
                comment: comment,
                reviewed-at: burn-block-height
              }
            )
            (ok true)
          )
          (err ERR-SERVICE-INACTIVE)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (initiate-relocation (service-id uint) (origin (string-ascii 100)) (destination (string-ascii 100)))
  (let ((service (map-get? services { service-id: service-id })) (reloc-id (var-get next-relocation-id)))
    (match service
      service-data
        (if (get active service-data)
          (begin
            (map-set relocations
              { relocation-id: reloc-id }
              {
                employee: tx-sender,
                service-id: service-id,
                origin: origin,
                destination: destination,
                status: "initiated",
                initiated-at: burn-block-height
              }
            )
            (var-set next-relocation-id (+ reloc-id u1))
            (ok reloc-id)
          )
          (err ERR-SERVICE-INACTIVE)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-relocation-status (relocation-id uint) (new-status (string-ascii 20)))
  (let ((relocation (map-get? relocations { relocation-id: relocation-id })))
    (match relocation
      reloc-data
        (begin
          (map-set relocations
            { relocation-id: relocation-id }
            (merge reloc-data { status: new-status })
          )
          (ok true)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-service (service-id uint))
  (map-get? services { service-id: service-id })
)

(define-read-only (get-relocation (relocation-id uint))
  (map-get? relocations { relocation-id: relocation-id })
)

(define-read-only (get-service-review (service-id uint) (reviewer principal))
  (map-get? service-reviews { service-id: service-id, reviewer: reviewer })
)
