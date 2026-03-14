;; title: high_voltage_electrician_registry
;; version: 1.0.0
;; summary: Smart contract for High Voltage Electrician Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-REGISTERED u409)
(define-constant ERR-INVALID-LICENSE u400)
(define-constant ERR-EXPIRED u403)

(define-data-var contract-owner principal tx-sender)
(define-data-var total-electricians uint u0)

(define-map electricians
  { electrician-id: principal }
  {
    name: (string-ascii 100),
    license-number: (string-ascii 50),
    certification-level: uint,
    registration-block: uint,
    expiration-block: uint,
    is-active: bool
  }
)

(define-map license-verification
  { license-number: (string-ascii 50) }
  { owner: principal, verified: bool }
)

(define-read-only (get-electrician (electrician-id principal))
  (map-get? electricians { electrician-id: electrician-id })
)

(define-read-only (is-electrician-active (electrician-id principal))
  (let ((electrician (map-get? electricians { electrician-id: electrician-id })))
    (if (is-some electrician)
      (ok (get is-active (unwrap-panic electrician)))
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-total-registered)
  (var-get total-electricians)
)

(define-public (register-electrician
  (name (string-ascii 100))
  (license-number (string-ascii 50))
  (certification-level uint)
  (expiration-blocks uint))
  (if (>= certification-level u1)
    (if (is-none (map-get? electricians { electrician-id: tx-sender }))
      (begin
        (map-set electricians
          { electrician-id: tx-sender }
          {
            name: name,
            license-number: license-number,
            certification-level: certification-level,
            registration-block: burn-block-height,
            expiration-block: (+ burn-block-height expiration-blocks),
            is-active: true
          }
        )
        (map-set license-verification
          { license-number: license-number }
          { owner: tx-sender, verified: true }
        )
        (var-set total-electricians (+ (var-get total-electricians) u1))
        (ok true)
      )
      (err ERR-ALREADY-REGISTERED)
    )
    (err ERR-INVALID-LICENSE)
  )
)

(define-public (revoke-certification (electrician-id principal))
  (if (is-eq tx-sender (var-get contract-owner))
    (let ((electrician (map-get? electricians { electrician-id: electrician-id })))
      (if (is-some electrician)
        (begin
          (map-set electricians
            { electrician-id: electrician-id }
            (merge (unwrap-panic electrician) { is-active: false })
          )
          (ok true)
        )
        (err ERR-NOT-FOUND)
      )
    )
    (err ERR-UNAUTHORIZED)
  )
)

(define-public (renew-certification (expiration-blocks uint))
  (let ((electrician (map-get? electricians { electrician-id: tx-sender })))
    (if (is-some electrician)
      (begin
        (map-set electricians
          { electrician-id: tx-sender }
          (merge (unwrap-panic electrician) { expiration-block: (+ burn-block-height expiration-blocks), is-active: true })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-certification-level (new-level uint))
  (let ((electrician (map-get? electricians { electrician-id: tx-sender })))
    (if (is-some electrician)
      (if (and (>= new-level u1) (<= new-level u5))
        (begin
          (map-set electricians
            { electrician-id: tx-sender }
            (merge (unwrap-panic electrician) { certification-level: new-level })
          )
          (ok true)
        )
        (err ERR-INVALID-LICENSE)
      )
      (err ERR-NOT-FOUND)
    )
  )
)
