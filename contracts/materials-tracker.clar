;; Decentralized Construction Materials Traceability
;; Materials Tracker Contract
;; Records material origin and certifications, tracks chain of custody, validates quality tests, and manages compliance documentation

;; Constants and errors
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-authorized (err u101))
(define-constant err-not-found (err u102))
(define-constant err-invalid-data (err u103))
(define-constant err-bad-state (err u104))

;; Status
(define-constant status-registered u1)
(define-constant status-in-transit u2)
(define-constant status-delivered u3)

;; Nonces
(define-data-var material-nonce uint u0)
(define-data-var cert-nonce uint u0)
(define-data-var test-nonce uint u0)
(define-data-var transfer-nonce uint u0)

;; Authorized parties (suppliers, labs, contractors)
(define-map authorized-parties
  { party: principal }
  { authorized: bool }
)

;; Material registry
(define-map materials
  { material-id: uint }
  {
    batch-number: (string-ascii 50),
    material-type: (string-ascii 50),
    specifications: (string-ascii 200),
    origin: (string-ascii 100),
    supplier: principal,
    status: uint,
    created-at: uint
  }
)

;; Current owner of material (chain-of-custody tip)
(define-map material-owners
  { material-id: uint }
  { owner: principal }
)

;; Certifications (e.g., mill certs, compliance docs)
(define-map certifications
  { cert-id: uint }
  {
    material-id: uint,
    cert-type: (string-ascii 50),
    issuer: principal,
    result: bool,
    notes: (string-ascii 200),
    issued-at: uint
  }
)

;; Quality tests (e.g., compressive strength, tensile tests)
(define-map quality-tests
  { test-id: uint }
  {
    material-id: uint,
    parameter: (string-ascii 50),
    value: int,
    unit: (string-ascii 20),
    pass: bool,
    tested-at: uint,
    tested-by: principal
  }
)

;; Custody transfers
(define-map custody-transfers
  { transfer-id: uint }
  {
    material-id: uint,
    from: principal,
    to: principal,
    location: (string-ascii 100),
    doc-hash: (buff 32),
    timestamp: uint
  }
)

;; Public: authorize and revoke parties (owner only)
(define-public (authorize-party (party principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set authorized-parties { party: party } { authorized: true })
    (ok true)
  )
)

(define-public (revoke-party (party principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set authorized-parties { party: party } { authorized: false })
    (ok true)
  )
)

;; Public: register a new material batch
(define-public (register-material
  (batch-number (string-ascii 50))
  (material-type (string-ascii 50))
  (specifications (string-ascii 200))
  (origin (string-ascii 100)))
  (let
    (
      (mid (+ (var-get material-nonce) u1))
    )
    (asserts! (is-authorized tx-sender) err-not-authorized)
    (asserts! (> (len batch-number) u0) err-invalid-data)

    (map-set materials
      { material-id: mid }
      {
        batch-number: batch-number,
        material-type: material-type,
        specifications: specifications,
        origin: origin,
        supplier: tx-sender,
        status: status-registered,
        created-at: stacks-block-height
      }
    )

    (map-set material-owners { material-id: mid } { owner: tx-sender })

    (var-set material-nonce mid)
    (ok mid)
  )
)

;; Public: add a certification entry
(define-public (add-certification
  (material-id uint)
  (cert-type (string-ascii 50))
  (result bool)
  (notes (string-ascii 200)))
  (let
    (
      (m (unwrap! (map-get? materials { material-id: material-id }) err-not-found))
      (cid (+ (var-get cert-nonce) u1))
    )
    (asserts! (is-authorized tx-sender) err-not-authorized)

    (map-set certifications
      { cert-id: cid }
      {
        material-id: material-id,
        cert-type: cert-type,
        issuer: tx-sender,
        result: result,
        notes: notes,
        issued-at: stacks-block-height
      }
    )

    (var-set cert-nonce cid)
    (ok cid)
  )
)

;; Public: record a quality test
(define-public (record-quality-test
  (material-id uint)
  (parameter (string-ascii 50))
  (value int)
  (unit (string-ascii 20))
  (pass bool))
  (let
    (
      (m (unwrap! (map-get? materials { material-id: material-id }) err-not-found))
      (tid (+ (var-get test-nonce) u1))
    )
    (asserts! (is-authorized tx-sender) err-not-authorized)

    (map-set quality-tests
      { test-id: tid }
      {
        material-id: material-id,
        parameter: parameter,
        value: value,
        unit: unit,
        pass: pass,
        tested-at: stacks-block-height,
        tested-by: tx-sender
      }
    )

    (var-set test-nonce tid)
    (ok tid)
  )
)

;; Public: transfer chain of custody
(define-public (transfer-custody
  (material-id uint)
  (to principal)
  (location (string-ascii 100))
  (doc-hash (buff 32)))
  (let
    (
      (owner-entry (unwrap! (map-get? material-owners { material-id: material-id }) err-not-found))
      (current-owner (get owner owner-entry))
      (tid (+ (var-get transfer-nonce) u1))
      (m (unwrap! (map-get? materials { material-id: material-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender current-owner) err-not-authorized)

    (map-set custody-transfers
      { transfer-id: tid }
      {
        material-id: material-id,
        from: current-owner,
        to: to,
        location: location,
        doc-hash: doc-hash,
        timestamp: stacks-block-height
      }
    )

    (map-set material-owners { material-id: material-id } { owner: to })

    (map-set materials
      { material-id: material-id }
      (merge m { status: status-in-transit })
    )

    (var-set transfer-nonce tid)
    (ok tid)
  )
)

;; Public: mark delivered (final site)
(define-public (mark-delivered (material-id uint))
  (let
    (
      (m (unwrap! (map-get? materials { material-id: material-id }) err-not-found))
      (owner-entry (unwrap! (map-get? material-owners { material-id: material-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get owner owner-entry)) err-not-authorized)
    (asserts! (not (is-eq (get status m) status-delivered)) err-bad-state)

    (map-set materials
      { material-id: material-id }
      (merge m { status: status-delivered })
    )
    (ok true)
  )
)

;; Read-only helpers
(define-read-only (is-authorized (party principal))
  (default-to false (get authorized (map-get? authorized-parties { party: party })))
)

(define-read-only (get-material (material-id uint))
  (map-get? materials { material-id: material-id })
)

(define-read-only (get-owner (material-id uint))
  (map-get? material-owners { material-id: material-id })
)

(define-read-only (get-cert (cert-id uint))
  (map-get? certifications { cert-id: cert-id })
)

(define-read-only (get-test (test-id uint))
  (map-get? quality-tests { test-id: test-id })
)

(define-read-only (get-transfer (transfer-id uint))
  (map-get? custody-transfers { transfer-id: transfer-id })
)

(define-read-only (get-material-nonce) (var-get material-nonce))
(define-read-only (get-cert-nonce) (var-get cert-nonce))
(define-read-only (get-test-nonce) (var-get test-nonce))
(define-read-only (get-transfer-nonce) (var-get transfer-nonce))

;; title: materials-tracker
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

