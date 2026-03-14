;; title: export_packaging_service_registry
;; version: 1.0.0
;; summary: Smart contract for Export Packaging Service Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-SERVICE-NOT-ACTIVE u403)

(define-data-var contract-owner principal tx-sender)
(define-data-var total-services uint u0)

(define-map services
  { service-id: uint }
  {
    provider: principal,
    name: (string-ascii 100),
    description: (string-ascii 256),
    certification: (string-ascii 50),
    rate-usd: uint,
    is-active: bool,
    created-at: uint,
    updated-at: uint
  }
)

(define-map provider-registry
  { provider: principal }
  {
    company-name: (string-ascii 100),
    email: (string-ascii 100),
    service-count: uint,
    rating: uint,
    registered-at: uint
  }
)

(define-map service-ratings
  { service-id: uint, rater: principal }
  { rating: uint, review: (string-ascii 200), rated-at: uint }
)

(define-public (register-provider (company-name (string-ascii 100)) (email (string-ascii 100)))
  (let ((provider tx-sender))
    (if (is-some (map-get? provider-registry { provider: provider }))
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set provider-registry
          { provider: provider }
          {
            company-name: company-name,
            email: email,
            service-count: u0,
            rating: u0,
            registered-at: burn-block-height
          }
        )
        (ok true)
      )
    )
  )
)

(define-public (register-service (name (string-ascii 100)) (description (string-ascii 256)) (certification (string-ascii 50)) (rate-usd uint))
  (let ((provider tx-sender) (service-id (+ (var-get total-services) u1)))
    (if (is-none (map-get? provider-registry { provider: provider }))
      (err ERR-UNAUTHORIZED)
      (begin
        (map-set services
          { service-id: service-id }
          {
            provider: provider,
            name: name,
            description: description,
            certification: certification,
            rate-usd: rate-usd,
            is-active: true,
            created-at: burn-block-height,
            updated-at: burn-block-height
          }
        )
        (var-set total-services service-id)
        (ok service-id)
      )
    )
  )
)

(define-public (deactivate-service (service-id uint))
  (match (map-get? services { service-id: service-id })
    service
      (if (is-eq (get provider service) tx-sender)
        (begin
          (map-set services
            { service-id: service-id }
            (merge service { is-active: false, updated-at: burn-block-height })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
    (err ERR-NOT-FOUND)
  )
)

(define-public (rate-service (service-id uint) (rating uint) (review (string-ascii 200)))
  (if (or (< rating u1) (> rating u5))
    (err ERR-INVALID-INPUT)
    (match (map-get? services { service-id: service-id })
      service
        (begin
          (map-set service-ratings
            { service-id: service-id, rater: tx-sender }
            { rating: rating, review: review, rated-at: burn-block-height }
          )
          (ok true)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-service-rate (service-id uint) (new-rate-usd uint))
  (match (map-get? services { service-id: service-id })
    service
      (if (is-eq (get provider service) tx-sender)
        (begin
          (map-set services
            { service-id: service-id }
            (merge service { rate-usd: new-rate-usd, updated-at: burn-block-height })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
    (err ERR-NOT-FOUND)
  )
)

(define-read-only (get-service (service-id uint))
  (map-get? services { service-id: service-id })
)

(define-read-only (get-provider-info (provider principal))
  (map-get? provider-registry { provider: provider })
)

(define-read-only (get-service-rating (service-id uint) (rater principal))
  (map-get? service-ratings { service-id: service-id, rater: rater })
)
