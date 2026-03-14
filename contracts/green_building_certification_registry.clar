;; title: green_building_certification_registry
;; version: 1.0.0
;; summary: Smart contract for Green Building Certification Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-CERTIFICATION u402)
(define-constant ERR-ALREADY-EXISTS u403)

(define-data-var next-building-id uint u0)
(define-data-var total-certified uint u0)

(define-map buildings
  { building-id: uint }
  {
    owner: principal,
    address: (string-ascii 100),
    certification-level: (string-ascii 20),
    created-at: uint,
    verified: bool
  }
)

(define-map certifications
  { cert-id: uint }
  {
    building-id: uint,
    cert-type: (string-ascii 30),
    issued-by: principal,
    issued-at: uint,
    expires-at: uint
  }
)

(define-map building-owners
  { owner: principal }
  { building-count: uint }
)

(define-read-only (get-building (building-id uint))
  (map-get? buildings { building-id: building-id })
)

(define-read-only (get-certification (cert-id uint))
  (map-get? certifications { cert-id: cert-id })
)

(define-read-only (get-owner-building-count (owner principal))
  (default-to u0 (get building-count (map-get? building-owners { owner: owner })))
)

(define-public (register-building (address (string-ascii 100)) (cert-level (string-ascii 20)))
  (let ((building-id (var-get next-building-id)))
    (if (or (is-eq cert-level "LEED") (is-eq cert-level "BREEAM"))
      (begin
        (map-set buildings
          { building-id: building-id }
          {
            owner: tx-sender,
            address: address,
            certification-level: cert-level,
            created-at: burn-block-height,
            verified: false
          }
        )
        (map-set building-owners
          { owner: tx-sender }
          { building-count: (+ (get-owner-building-count tx-sender) u1) }
        )
        (var-set next-building-id (+ building-id u1))
        (ok building-id)
      )
      (err ERR-INVALID-CERTIFICATION)
    )
  )
)

(define-public (verify-building (building-id uint))
  (let ((building (map-get? buildings { building-id: building-id })))
    (if (is-none building)
      (err ERR-NOT-FOUND)
      (if (is-eq tx-sender CONTRACT-OWNER)
        (begin
          (map-set buildings
            { building-id: building-id }
            (merge (unwrap-panic building) { verified: true })
          )
          (var-set total-certified (+ (var-get total-certified) u1))
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
    )
  )
)

(define-public (issue-certification (building-id uint) (cert-type (string-ascii 30)) (expires-in uint))
  (let ((building (map-get? buildings { building-id: building-id })) (cert-id (var-get next-building-id)))
    (if (is-none building)
      (err ERR-NOT-FOUND)
      (if (is-eq tx-sender CONTRACT-OWNER)
        (begin
          (map-set certifications
            { cert-id: cert-id }
            {
              building-id: building-id,
              cert-type: cert-type,
              issued-by: tx-sender,
              issued-at: burn-block-height,
              expires-at: (+ burn-block-height expires-in)
            }
          )
          (var-set next-building-id (+ cert-id u1))
          (ok cert-id)
        )
        (err ERR-UNAUTHORIZED)
      )
    )
  )
)

(define-public (revoke-certification (cert-id uint))
  (if (is-eq tx-sender CONTRACT-OWNER)
    (begin
      (map-delete certifications { cert-id: cert-id })
      (ok true)
    )
    (err ERR-UNAUTHORIZED)
  )
)

(define-read-only (get-total-certified)
  (var-get total-certified)
)
