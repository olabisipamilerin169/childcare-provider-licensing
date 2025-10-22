;; childcare-licensor
;; Manages childcare provider licenses with background check integration and safety inspections

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-status (err u103))
(define-constant err-background-check-failed (err u104))

(define-data-var next-license-id uint u1)
(define-data-var next-inspection-id uint u1)

(define-map licenses
  { license-id: uint }
  {
    provider: principal,
    facility-name: (string-utf8 100),
    facility-address: (string-utf8 200),
    capacity: uint,
    issued-at: uint,
    expires-at: uint,
    status: (string-ascii 20),
    background-check-passed: bool,
    background-check-date: uint
  }
)

(define-map inspections
  { inspection-id: uint }
  {
    license-id: uint,
    inspector: principal,
    inspection-date: uint,
    passed: bool,
    violations-found: uint,
    notes: (string-utf8 500)
  }
)

(define-map provider-licenses
  { provider: principal }
  { license-id: uint }
)

(define-read-only (get-license (license-id uint))
  (map-get? licenses { license-id: license-id })
)

(define-read-only (get-inspection (inspection-id uint))
  (map-get? inspections { inspection-id: inspection-id })
)

(define-read-only (get-provider-license (provider principal))
  (match (map-get? provider-licenses { provider: provider })
    entry (map-get? licenses { license-id: (get license-id entry) })
    none)
)

(define-public (submit-application
    (provider principal)
    (facility-name (string-utf8 100))
    (facility-address (string-utf8 200))
    (capacity uint)
  )
  (let ((license-id (var-get next-license-id)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set licenses
      { license-id: license-id }
      {
        provider: provider,
        facility-name: facility-name,
        facility-address: facility-address,
        capacity: capacity,
        issued-at: stacks-block-height,
        expires-at: (+ stacks-block-height u52560),
        status: "pending",
        background-check-passed: false,
        background-check-date: u0
      })
    (map-set provider-licenses { provider: provider } { license-id: license-id })
    (var-set next-license-id (+ license-id u1))
    (ok license-id))
)

(define-public (approve-background-check (license-id uint) (passed bool))
  (let ((license (unwrap! (map-get? licenses { license-id: license-id }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set licenses
      { license-id: license-id }
      (merge license {
        background-check-passed: passed,
        background-check-date: stacks-block-height,
        status: (if passed "active" "denied")
      }))
    (ok true))
)

(define-public (record-inspection
    (license-id uint)
    (passed bool)
    (violations-found uint)
    (notes (string-utf8 500))
  )
  (let
    (
      (inspection-id (var-get next-inspection-id))
      (license (unwrap! (map-get? licenses { license-id: license-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set inspections
      { inspection-id: inspection-id }
      {
        license-id: license-id,
        inspector: tx-sender,
        inspection-date: stacks-block-height,
        passed: passed,
        violations-found: violations-found,
        notes: notes
      })
    (var-set next-inspection-id (+ inspection-id u1))
    (ok inspection-id))
)

(define-public (suspend-license (license-id uint))
  (let ((license (unwrap! (map-get? licenses { license-id: license-id }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set licenses
      { license-id: license-id }
      (merge license { status: "suspended" }))
    (ok true))
)

(define-public (revoke-license (license-id uint))
  (let ((license (unwrap! (map-get? licenses { license-id: license-id }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set licenses
      { license-id: license-id }
      (merge license { status: "revoked" }))
    (ok true))
)

(define-public (renew-license (license-id uint))
  (let ((license (unwrap! (map-get? licenses { license-id: license-id }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (get background-check-passed license) err-background-check-failed)
    (map-set licenses
      { license-id: license-id }
      (merge license { 
        expires-at: (+ stacks-block-height u52560),
        status: "active"
      }))
    (ok true))
)
