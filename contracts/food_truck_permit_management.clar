;; title: food_truck_permit_management
;; version: 1.0.0
;; summary: Smart contract for Food Truck Permit Management

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-PERMIT-EXPIRED u402)
(define-constant ERR-INVALID-STATUS u403)
(define-constant ERR-ALREADY-EXISTS u409)

(define-constant PERMIT-ACTIVE "active")
(define-constant PERMIT-EXPIRED "expired")
(define-constant PERMIT-REVOKED "revoked")
(define-constant PERMIT-PENDING "pending")

(define-data-var next-permit-id uint u1)
(define-data-var contract-owner principal tx-sender)

(define-map permits
  { permit-id: uint }
  {
    owner: principal,
    truck-name: (string-utf8 50),
    location: (string-utf8 100),
    status: (string-ascii 10),
    issue-height: uint,
    expiration-height: uint,
    license-number: (string-ascii 20)
  }
)

(define-map permit-by-owner
  { owner: principal }
  { permit-id: uint }
)

(define-map location-registry
  { location: (string-utf8 100) }
  { permit-id: uint }
)

(define-read-only (get-permit (permit-id uint))
  (map-get? permits { permit-id: permit-id })
)

(define-read-only (get-owner-permit (owner principal))
  (map-get? permit-by-owner { owner: owner })
)

(define-read-only (is-permit-active (permit-id uint))
  (let ((permit (map-get? permits { permit-id: permit-id })))
    (if (is-none permit)
      false
      (let ((permit-data (unwrap! permit false)))
        (and
          (is-eq (get status permit-data) PERMIT-ACTIVE)
          (> (get expiration-height permit-data) burn-block-height)
        )
      )
    )
  )
)

(define-public (apply-for-permit (truck-name (string-utf8 50)) (location (string-utf8 100)) (license-number (string-ascii 20)))
  (let ((existing (map-get? permit-by-owner { owner: tx-sender })))
    (if (is-some existing)
      (err ERR-ALREADY-EXISTS)
      (let ((new-id (var-get next-permit-id)))
        (begin
          (map-set permits
            { permit-id: new-id }
            {
              owner: tx-sender,
              truck-name: truck-name,
              location: location,
              status: PERMIT-PENDING,
              issue-height: burn-block-height,
              expiration-height: (+ burn-block-height u52560),
              license-number: license-number
            }
          )
          (map-set permit-by-owner
            { owner: tx-sender }
            { permit-id: new-id }
          )
          (map-set location-registry
            { location: location }
            { permit-id: new-id }
          )
          (var-set next-permit-id (+ new-id u1))
          (ok new-id)
        )
      )
    )
  )
)

(define-public (approve-permit (permit-id uint))
  (if (not (is-eq tx-sender (var-get contract-owner)))
    (err ERR-UNAUTHORIZED)
    (let ((permit (map-get? permits { permit-id: permit-id })))
      (if (is-none permit)
        (err ERR-NOT-FOUND)
        (let ((permit-data (unwrap! permit (err ERR-NOT-FOUND))))
          (begin
            (map-set permits
              { permit-id: permit-id }
              (merge permit-data { status: PERMIT-ACTIVE })
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (renew-permit (permit-id uint) (new-duration uint))
  (let ((permit (map-get? permits { permit-id: permit-id })))
    (if (is-none permit)
      (err ERR-NOT-FOUND)
      (let ((permit-data (unwrap! permit (err ERR-NOT-FOUND))))
        (if (not (is-eq (get owner permit-data) tx-sender))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set permits
              { permit-id: permit-id }
              (merge permit-data { expiration-height: (+ burn-block-height new-duration) })
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (revoke-permit (permit-id uint))
  (if (not (is-eq tx-sender (var-get contract-owner)))
    (err ERR-UNAUTHORIZED)
    (let ((permit (map-get? permits { permit-id: permit-id })))
      (if (is-none permit)
        (err ERR-NOT-FOUND)
        (let ((permit-data (unwrap! permit (err ERR-NOT-FOUND))))
          (begin
            (map-set permits
              { permit-id: permit-id }
              (merge permit-data { status: PERMIT-REVOKED })
            )
            (ok true)
          )
        )
      )
    )
  )
)
