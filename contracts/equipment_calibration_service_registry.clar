;; title: equipment_calibration_service_registry
;; version: 1.0.0
;; summary: Smart contract for Equipment Calibration Service Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-map service-providers
  { provider-id: uint }
  {
    name: (string-ascii 100),
    address: principal,
    certification-level: uint,
    active: bool,
    created-at: uint
  }
)

(define-map calibration-records
  { record-id: uint }
  {
    provider-id: uint,
    equipment-type: (string-ascii 50),
    equipment-serial: (string-ascii 100),
    calibration-date: uint,
    next-due-date: uint,
    status: (string-ascii 20),
    client-address: principal
  }
)

(define-map service-ratings
  { provider-id: uint }
  {
    total-ratings: uint,
    average-score: uint,
    total-jobs: uint
  }
)

(define-data-var next-provider-id uint u1)
(define-data-var next-record-id uint u1)
(define-data-var total-services uint u0)

(define-public (register-service-provider (name (string-ascii 100)) (cert-level uint))
  (let ((provider-id (var-get next-provider-id)))
    (if (> cert-level u5)
      (err ERR-INVALID-INPUT)
      (begin
        (map-set service-providers
          { provider-id: provider-id }
          {
            name: name,
            address: tx-sender,
            certification-level: cert-level,
            active: true,
            created-at: burn-block-height
          }
        )
        (map-set service-ratings
          { provider-id: provider-id }
          { total-ratings: u0, average-score: u0, total-jobs: u0 }
        )
        (var-set next-provider-id (+ provider-id u1))
        (var-set total-services (+ (var-get total-services) u1))
        (ok provider-id)
      )
    )
  )
)

(define-public (submit-calibration-record (provider-id uint) (equipment-type (string-ascii 50)) (equipment-serial (string-ascii 100)) (days-valid uint))
  (let ((record-id (var-get next-record-id)))
    (match (map-get? service-providers { provider-id: provider-id })
      provider (if (is-eq (get address provider) tx-sender)
        (begin
          (map-set calibration-records
            { record-id: record-id }
            {
              provider-id: provider-id,
              equipment-type: equipment-type,
              equipment-serial: equipment-serial,
              calibration-date: burn-block-height,
              next-due-date: (+ burn-block-height (* days-valid u10)),
              status: "completed",
              client-address: tx-sender
            }
          )
          (var-set next-record-id (+ record-id u1))
          (ok record-id)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (rate-service-provider (provider-id uint) (score uint))
  (if (or (< score u1) (> score u5))
    (err ERR-INVALID-INPUT)
    (match (map-get? service-ratings { provider-id: provider-id })
      ratings (let ((new-total (+ (get total-ratings ratings) u1)) (current-avg (get average-score ratings)))
        (map-set service-ratings
          { provider-id: provider-id }
          {
            total-ratings: new-total,
            average-score: (/ (+ (* current-avg (get total-ratings ratings)) score) new-total),
            total-jobs: (+ (get total-jobs ratings) u1)
          }
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-provider (provider-id uint))
  (if (not (is-eq tx-sender CONTRACT-OWNER))
    (err ERR-UNAUTHORIZED)
    (match (map-get? service-providers { provider-id: provider-id })
      provider (begin
        (map-set service-providers
          { provider-id: provider-id }
          (merge provider { active: false })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-provider-info (provider-id uint))
  (map-get? service-providers { provider-id: provider-id })
)

(define-read-only (get-calibration-record (record-id uint))
  (map-get? calibration-records { record-id: record-id })
)

(define-read-only (get-provider-rating (provider-id uint))
  (map-get? service-ratings { provider-id: provider-id })
)
