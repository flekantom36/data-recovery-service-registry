;; title: data_recovery_service_registry
;; version: 1.0.0
;; summary: Smart contract for Data Recovery Service Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-SERVICE-INACTIVE u503)

(define-map services
  { service-id: uint }
  {
    provider: principal,
    name: (string-ascii 100),
    description: (string-ascii 500),
    recovery-rate: uint,
    price-per-gb: uint,
    is-active: bool,
    created-at: uint,
    rating: uint
  }
)

(define-map service-requests
  { request-id: uint }
  {
    requester: principal,
    service-id: uint,
    data-size-gb: uint,
    status: (string-ascii 20),
    created-at: uint,
    completed-at: uint
  }
)

(define-map provider-stats
  { provider: principal }
  {
    total-recoveries: uint,
    successful-recoveries: uint,
    total-revenue: uint
  }
)

(define-data-var next-service-id uint u1)
(define-data-var next-request-id uint u1)
(define-data-var contract-owner principal tx-sender)

(define-public (register-service (name (string-ascii 100)) (description (string-ascii 500)) (recovery-rate uint) (price-per-gb uint))
  (let ((service-id (var-get next-service-id)))
    (if (> (len name) u0)
      (begin
        (map-set services
          { service-id: service-id }
          {
            provider: tx-sender,
            name: name,
            description: description,
            recovery-rate: recovery-rate,
            price-per-gb: price-per-gb,
            is-active: true,
            created-at: burn-block-height,
            rating: u0
          }
        )
        (var-set next-service-id (+ service-id u1))
        (ok service-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (create-recovery-request (service-id uint) (data-size-gb uint))
  (let ((service (map-get? services { service-id: service-id })))
    (match service
      service-data
        (if (get is-active service-data)
          (let ((request-id (var-get next-request-id)))
            (map-set service-requests
              { request-id: request-id }
              {
                requester: tx-sender,
                service-id: service-id,
                data-size-gb: data-size-gb,
                status: "pending",
                created-at: burn-block-height,
                completed-at: u0
              }
            )
            (var-set next-request-id (+ request-id u1))
            (ok request-id)
          )
          (err ERR-SERVICE-INACTIVE)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-request-status (request-id uint) (new-status (string-ascii 20)))
  (let ((request (map-get? service-requests { request-id: request-id })))
    (match request
      req-data
        (let ((service (map-get? services { service-id: (get service-id req-data) })))
          (match service
            svc-data
              (if (is-eq tx-sender (get provider svc-data))
                (begin
                  (map-set service-requests
                    { request-id: request-id }
                    (merge req-data { status: new-status, completed-at: (if (is-eq new-status "completed") burn-block-height u0) })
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

(define-public (rate-service (service-id uint) (rating uint))
  (if (and (>= rating u1) (<= rating u5))
    (let ((service (map-get? services { service-id: service-id })))
      (match service
        svc-data
          (begin
            (map-set services
              { service-id: service-id }
              (merge svc-data { rating: rating })
            )
            (ok true)
          )
        (err ERR-NOT-FOUND)
      )
    )
    (err ERR-INVALID-INPUT)
  )
)

(define-public (deactivate-service (service-id uint))
  (let ((service (map-get? services { service-id: service-id })))
    (match service
      svc-data
        (if (is-eq tx-sender (get provider svc-data))
          (begin
            (map-set services
              { service-id: service-id }
              (merge svc-data { is-active: false })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-service (service-id uint))
  (map-get? services { service-id: service-id })
)

(define-read-only (get-request (request-id uint))
  (map-get? service-requests { request-id: request-id })
)

(define-read-only (get-provider-stats (provider principal))
  (map-get? provider-stats { provider: provider })
)
