;; Glazier Licensing Contract
;; Issues and manages permits for window installation and glass replacement companies

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ALREADY-LICENSED (err u101))
(define-constant ERR-NOT-LICENSED (err u102))
(define-constant ERR-INVALID-INPUT (err u103))
(define-constant ERR-LICENSE-EXPIRED (err u104))
(define-constant ERR-INSUFFICIENT-PAYMENT (err u105))

;; License fee in microSTX
(define-constant LICENSE-FEE u1000000)
(define-constant RENEWAL-FEE u500000)

;; Data Variables
(define-data-var next-license-id uint u1)
(define-data-var contract-admin principal CONTRACT-OWNER)

;; License status types
(define-constant STATUS-ACTIVE u1)
(define-constant STATUS-SUSPENDED u2)
(define-constant STATUS-EXPIRED u3)
(define-constant STATUS-REVOKED u4)

;; Data Maps
(define-map licenses
  { license-id: uint }
  {
    contractor: principal,
    company-name: (string-ascii 100),
    license-type: (string-ascii 50),
    issue-date: uint,
    expiry-date: uint,
    status: uint,
    performance-score: uint
  }
)

(define-map contractor-licenses
  { contractor: principal }
  { license-id: uint }
)

(define-map license-types
  { type-name: (string-ascii 50) }
  {
    description: (string-ascii 200),
    requirements: (string-ascii 300),
    fee: uint,
    validity-period: uint
  }
)

;; Initialize license types
(map-set license-types
  { type-name: "RESIDENTIAL-GLAZIER" }
  {
    description: "Residential window installation and glass replacement",
    requirements: "2+ years experience, safety certification, insurance",
    fee: LICENSE-FEE,
    validity-period: u31536000 ;; 1 year in seconds
  }
)

(map-set license-types
  { type-name: "COMMERCIAL-GLAZIER" }
  {
    description: "Commercial and high-rise window installation",
    requirements: "5+ years experience, advanced safety cert, bonded",
    fee: (* LICENSE-FEE u2),
    validity-period: u31536000
  }
)

;; Public Functions

;; Apply for a glazier license
(define-public (apply-for-license (company-name (string-ascii 100)) (license-type (string-ascii 50)))
  (let
    (
      (license-id (var-get next-license-id))
      (current-time (unwrap! (get-block-info? time (- block-height u1)) ERR-INVALID-INPUT))
      (type-info (unwrap! (map-get? license-types { type-name: license-type }) ERR-INVALID-INPUT))
      (fee (get fee type-info))
      (validity-period (get validity-period type-info))
    )
    (asserts! (is-none (map-get? contractor-licenses { contractor: tx-sender })) ERR-ALREADY-LICENSED)
    (asserts! (>= (stx-get-balance tx-sender) fee) ERR-INSUFFICIENT-PAYMENT)

    ;; Transfer license fee
    (try! (stx-transfer? fee tx-sender (var-get contract-admin)))

    ;; Create license record
    (map-set licenses
      { license-id: license-id }
      {
        contractor: tx-sender,
        company-name: company-name,
        license-type: license-type,
        issue-date: current-time,
        expiry-date: (+ current-time validity-period),
        status: STATUS-ACTIVE,
        performance-score: u100
      }
    )

    ;; Map contractor to license
    (map-set contractor-licenses
      { contractor: tx-sender }
      { license-id: license-id }
    )

    ;; Increment license ID
    (var-set next-license-id (+ license-id u1))

    (ok license-id)
  )
)

;; Renew license
(define-public (renew-license)
  (let
    (
      (contractor-info (unwrap! (map-get? contractor-licenses { contractor: tx-sender }) ERR-NOT-LICENSED))
      (license-id (get license-id contractor-info))
      (license-info (unwrap! (map-get? licenses { license-id: license-id }) ERR-NOT-LICENSED))
      (current-time (unwrap! (get-block-info? time (- block-height u1)) ERR-INVALID-INPUT))
      (new-expiry (+ current-time u31536000))
    )
    (asserts! (>= (stx-get-balance tx-sender) RENEWAL-FEE) ERR-INSUFFICIENT-PAYMENT)

    ;; Transfer renewal fee
    (try! (stx-transfer? RENEWAL-FEE tx-sender (var-get contract-admin)))

    ;; Update license
    (map-set licenses
      { license-id: license-id }
      (merge license-info {
        expiry-date: new-expiry,
        status: STATUS-ACTIVE
      })
    )

    (ok true)
  )
)

;; Update performance score (admin only)
(define-public (update-performance-score (contractor principal) (new-score uint))
  (let
    (
      (contractor-info (unwrap! (map-get? contractor-licenses { contractor: contractor }) ERR-NOT-LICENSED))
      (license-id (get license-id contractor-info))
      (license-info (unwrap! (map-get? licenses { license-id: license-id }) ERR-NOT-LICENSED))
    )
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR-NOT-AUTHORIZED)
    (asserts! (<= new-score u100) ERR-INVALID-INPUT)

    (map-set licenses
      { license-id: license-id }
      (merge license-info { performance-score: new-score })
    )

    (ok true)
  )
)

;; Suspend license (admin only)
(define-public (suspend-license (contractor principal))
  (let
    (
      (contractor-info (unwrap! (map-get? contractor-licenses { contractor: contractor }) ERR-NOT-LICENSED))
      (license-id (get license-id contractor-info))
      (license-info (unwrap! (map-get? licenses { license-id: license-id }) ERR-NOT-LICENSED))
    )
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR-NOT-AUTHORIZED)

    (map-set licenses
      { license-id: license-id }
      (merge license-info { status: STATUS-SUSPENDED })
    )

    (ok true)
  )
)

;; Read-only functions

;; Get license info
(define-read-only (get-license-info (license-id uint))
  (map-get? licenses { license-id: license-id })
)

;; Get contractor license
(define-read-only (get-contractor-license (contractor principal))
  (match (map-get? contractor-licenses { contractor: contractor })
    contractor-info (map-get? licenses { license-id: (get license-id contractor-info) })
    none
  )
)

;; Check if contractor is licensed and active
(define-read-only (is-contractor-active (contractor principal))
  (match (get-contractor-license contractor)
    license-info
      (let
        (
          (current-time (default-to u0 (get-block-info? time (- block-height u1))))
          (status (get status license-info))
          (expiry (get expiry-date license-info))
        )
        (and
          (is-eq status STATUS-ACTIVE)
          (> expiry current-time)
        )
      )
    false
  )
)

;; Get license type info
(define-read-only (get-license-type-info (type-name (string-ascii 50)))
  (map-get? license-types { type-name: type-name })
)
