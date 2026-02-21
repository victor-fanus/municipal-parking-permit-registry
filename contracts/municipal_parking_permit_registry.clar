;; title: municipal_parking_permit_registry
;; version: 1.0.0
;; summary: Smart contract for Municipal Parking Permit Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-PERMIT-EXPIRED u402)
(define-constant ERR-INVALID-ZONE u403)
(define-constant ERR-ALREADY-EXISTS u409)

(define-constant CONTRACT-OWNER tx-sender)
(define-constant PERMIT-DURATION u52560)

(define-map permits
  { permit-id: uint }
  {
    owner: principal,
    vehicle-plate: (string-ascii 20),
    zone: (string-ascii 10),
    created-at: uint,
    expires-at: uint,
    active: bool
  }
)

(define-map vehicle-permits
  { vehicle-plate: (string-ascii 20) }
  { permit-id: uint }
)

(define-map zone-rates
  { zone: (string-ascii 10) }
  { daily-rate: uint }
)

(define-data-var next-permit-id uint u1)
(define-data-var total-permits uint u0)

(define-public (register-permit (vehicle-plate (string-ascii 20)) (zone (string-ascii 10)))
  (let (
    (permit-id (var-get next-permit-id))
    (zone-exists (map-get? zone-rates { zone: zone }))
  )
    (asserts! (is-some zone-exists) (err ERR-INVALID-ZONE))
    (asserts! (is-none (map-get? vehicle-permits { vehicle-plate: vehicle-plate })) (err ERR-ALREADY-EXISTS))
    (map-set permits
      { permit-id: permit-id }
      {
        owner: tx-sender,
        vehicle-plate: vehicle-plate,
        zone: zone,
        created-at: burn-block-height,
        expires-at: (+ burn-block-height PERMIT-DURATION),
        active: true
      }
    )
    (map-set vehicle-permits { vehicle-plate: vehicle-plate } { permit-id: permit-id })
    (var-set next-permit-id (+ permit-id u1))
    (var-set total-permits (+ (var-get total-permits) u1))
    (ok permit-id)
  )
)

(define-public (renew-permit (permit-id uint))
  (let (
    (permit (map-get? permits { permit-id: permit-id }))
  )
    (asserts! (is-some permit) (err ERR-NOT-FOUND))
    (asserts! (is-eq (get owner (unwrap-panic permit)) tx-sender) (err ERR-UNAUTHORIZED))
    (map-set permits
      { permit-id: permit-id }
      (merge (unwrap-panic permit) { expires-at: (+ burn-block-height PERMIT-DURATION), active: true })
    )
    (ok true)
  )
)

(define-public (revoke-permit (permit-id uint))
  (let (
    (permit (map-get? permits { permit-id: permit-id }))
  )
    (asserts! (is-some permit) (err ERR-NOT-FOUND))
    (asserts! (is-eq (get owner (unwrap-panic permit)) tx-sender) (err ERR-UNAUTHORIZED))
    (map-set permits
      { permit-id: permit-id }
      (merge (unwrap-panic permit) { active: false })
    )
    (ok true)
  )
)

(define-public (set-zone-rate (zone (string-ascii 10)) (daily-rate uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (map-set zone-rates { zone: zone } { daily-rate: daily-rate })
    (ok true)
  )
)

(define-read-only (get-permit (permit-id uint))
  (map-get? permits { permit-id: permit-id })
)

(define-read-only (get-vehicle-permit (vehicle-plate (string-ascii 20)))
  (let (
    (permit-ref (map-get? vehicle-permits { vehicle-plate: vehicle-plate }))
  )
    (if (is-some permit-ref)
      (map-get? permits { permit-id: (get permit-id (unwrap-panic permit-ref)) })
      none
    )
  )
)

(define-read-only (is-permit-valid (permit-id uint))
  (let (
    (permit (map-get? permits { permit-id: permit-id }))
  )
    (if (is-some permit)
      (and (get active (unwrap-panic permit)) (< burn-block-height (get expires-at (unwrap-panic permit))))
      false
    )
  )
)
