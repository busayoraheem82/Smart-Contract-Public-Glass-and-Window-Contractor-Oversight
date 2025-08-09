;; Emergency Glass Repair Coordination Contract
;; Manages 24/7 glass repair services for public buildings

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u500))
(define-constant ERR-INVALID-INPUT (err u501))
(define-constant ERR-NOT-FOUND (err u502))
(define-constant ERR-ALREADY-ASSIGNED (err u503))
(define-constant ERR-INSUFFICIENT-FUNDS (err u504))

;; Emergency priority levels
(define-constant PRIORITY-CRITICAL u1) ;; Immediate safety hazard
(define-constant PRIORITY-HIGH u2) ;; Security breach
(define-constant PRIORITY-MEDIUM u3) ;; Weather exposure
(define-constant PRIORITY-LOW u4) ;; Cosmetic damage

;; Response time requirements (in minutes)
(define-constant RESPONSE-CRITICAL u30)
(define-constant RESPONSE-HIGH u120)
(define-constant RESPONSE-MEDIUM u240)
(define-constant RESPONSE-LOW u480)

;; Repair status
(define-constant STATUS-REPORTED u1)
(define-constant STATUS-ASSIGNED u2)
(define-constant STATUS-IN-PROGRESS u3)
(define-constant STATUS-COMPLETED u4)
(define-constant STATUS-VERIFIED u5)

;; Data Variables
(define-data-var next-emergency-id uint u1)
(define-data-var emergency-fund uint u0)
(define-data-var contract-admin principal CONTRACT-OWNER)

;; Data Maps
(define-map emergency-repairs
  { emergency-id: uint }
  {
    reporter: principal,
    building-address: (string-ascii 200),
    building-type: (string-ascii 100),
    damage-description: (string-ascii 500),
    priority-level: uint,
    report-time: uint,
    assigned-contractor: (optional principal),
    assignment-time: (optional uint),
    completion-time: (optional uint),
    verification-time: (optional uint),
    status: uint,
    estimated-cost: uint,
    actual-cost: uint
  }
)

(define-map emergency-contractors
  { contractor: principal }
  {
    company-name: (string-ascii 100),
    emergency-certified: bool,
    response-zones: (list 10 (string-ascii 50)),
    availability-24-7: bool,
    average-response-time: uint,
    completion-rate: uint,
    quality-rating: uint
  }
)

(define-map contractor-availability
  { contractor: principal }
  {
    currently-available: bool,
    active-assignments: uint,
    max-concurrent-jobs: uint,
    last-updated: uint
  }
)

(define-map payment-records
  { emergency-id: uint }
  {
    contractor: principal,
    amount: uint,
    payment-time: uint,
    payment-method: (string-ascii 50),
    approved-by: principal
  }
)

(define-map response-metrics
  { contractor: principal }
  {
    total-assignments: uint,
    completed-jobs: uint,
    average-response: uint,
    customer-rating: uint,
    penalty-points: uint
  }
)

;; Public Functions

;; Report emergency repair
(define-public (report-emergency
  (building-address (string-ascii 200))
  (building-type (string-ascii 100))
  (damage-description (string-ascii 500))
  (priority-level uint))
  (let
    (
      (emergency-id (var-get next-emergency-id))
      (current-time (unwrap! (get-block-info? time (- block-height u1)) ERR-INVALID-INPUT))
    )
    (asserts! (<= priority-level u4) ERR-INVALID-INPUT)
    (asserts! (> priority-level u0) ERR-INVALID-INPUT)

    (map-set emergency-repairs
      { emergency-id: emergency-id }
      {
        reporter: tx-sender,
        building-address: building-address,
        building-type: building-type,
        damage-description: damage-description,
        priority-level: priority-level,
        report-time: current-time,
        assigned-contractor: none,
        assignment-time: none,
        completion-time: none,
        verification-time: none,
        status: STATUS-REPORTED,
        estimated-cost: u0,
        actual-cost: u0
      }
    )

    (var-set next-emergency-id (+ emergency-id u1))
    (ok emergency-id)
  )
)

;; Assign contractor to emergency
(define-public (assign-contractor (emergency-id uint) (contractor principal))
  (let
    (
      (emergency (unwrap! (map-get? emergency-repairs { emergency-id: emergency-id }) ERR-NOT-FOUND))
      (contractor-info (unwrap! (map-get? emergency-contractors { contractor: contractor }) ERR-NOT-FOUND))
      (availability (unwrap! (map-get? contractor-availability { contractor: contractor }) ERR-NOT-FOUND))
      (current-time (unwrap! (get-block-info? time (- block-height u1)) ERR-INVALID-INPUT))
    )
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR-NOT-AUTHORIZED)
    (asserts! (is-none (get assigned-contractor emergency)) ERR-ALREADY-ASSIGNED)
    (asserts! (get emergency-certified contractor-info) ERR-NOT-AUTHORIZED)
    (asserts! (get currently-available availability) ERR-NOT-AUTHORIZED)

    ;; Update emergency record
    (map-set emergency-repairs
      { emergency-id: emergency-id }
      (merge emergency {
        assigned-contractor: (some contractor),
        assignment-time: (some current-time),
        status: STATUS-ASSIGNED
      })
    )

    ;; Update contractor availability
    (map-set contractor-availability
      { contractor: contractor }
      (merge availability {
        active-assignments: (+ (get active-assignments availability) u1)
      })
    )

    (ok true)
  )
)

;; Update repair status
(define-public (update-repair-status (emergency-id uint) (new-status uint))
  (let
    (
      (emergency (unwrap! (map-get? emergency-repairs { emergency-id: emergency-id }) ERR-NOT-FOUND))
      (assigned-contractor (unwrap! (get assigned-contractor emergency) ERR-NOT-FOUND))
      (current-time (unwrap! (get-block-info? time (- block-height u1)) ERR-INVALID-INPUT))
    )
    (asserts!
      (or
        (is-eq tx-sender assigned-contractor)
        (is-eq tx-sender (var-get contract-admin))
      )
      ERR-NOT-AUTHORIZED
    )
    (asserts! (<= new-status u5) ERR-INVALID-INPUT)

    (let
      (
        (updated-emergency (merge emergency { status: new-status }))
      )
      ;; Update completion time if status is completed
      (if (is-eq new-status STATUS-COMPLETED)
        (map-set emergency-repairs
          { emergency-id: emergency-id }
          (merge updated-emergency { completion-time: (some current-time) })
        )
        (map-set emergency-repairs
          { emergency-id: emergency-id }
          updated-emergency
        )
      )

      ;; Update contractor availability if job completed
      (if (is-eq new-status STATUS-COMPLETED)
        (let
          (
            (availability (unwrap! (map-get? contractor-availability { contractor: assigned-contractor }) ERR-NOT-FOUND))
          )
          (map-set contractor-availability
            { contractor: assigned-contractor }
            (merge availability {
              active-assignments: (if (> (get active-assignments availability) u0)
                (- (get active-assignments availability) u1)
                u0
              )
            })
          )
        )
        true
      )

      (ok true)
    )
  )
)

;; Register emergency contractor
(define-public (register-emergency-contractor
  (contractor principal)
  (company-name (string-ascii 100))
  (response-zones (list 10 (string-ascii 50)))
  (availability-24-7 bool))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR-NOT-AUTHORIZED)

    (map-set emergency-contractors
      { contractor: contractor }
      {
        company-name: company-name,
        emergency-certified: true,
        response-zones: response-zones,
        availability-24-7: availability-24-7,
        average-response-time: u0,
        completion-rate: u100,
        quality-rating: u100
      }
    )

    (map-set contractor-availability
      { contractor: contractor }
      {
        currently-available: true,
        active-assignments: u0,
        max-concurrent-jobs: u3,
        last-updated: (default-to u0 (get-block-info? time (- block-height u1)))
      }
    )

    (ok true)
  )
)

;; Process emergency payment
(define-public (process-payment (emergency-id uint) (amount uint))
  (let
    (
      (emergency (unwrap! (map-get? emergency-repairs { emergency-id: emergency-id }) ERR-NOT-FOUND))
      (contractor (unwrap! (get assigned-contractor emergency) ERR-NOT-FOUND))
      (current-time (unwrap! (get-block-info? time (- block-height u1)) ERR-INVALID-INPUT))
    )
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status emergency) STATUS-COMPLETED) ERR-INVALID-INPUT)
    (asserts! (<= amount (var-get emergency-fund)) ERR-INSUFFICIENT-FUNDS)

    ;; Transfer payment
    (try! (stx-transfer? amount (as-contract tx-sender) contractor))

    ;; Record payment
    (map-set payment-records
      { emergency-id: emergency-id }
      {
        contractor: contractor,
        amount: amount,
        payment-time: current-time,
        payment-method: "STX",
        approved-by: tx-sender
      }
    )

    ;; Update emergency fund
    (var-set emergency-fund (- (var-get emergency-fund) amount))

    ;; Update emergency record
    (map-set emergency-repairs
      { emergency-id: emergency-id }
      (merge emergency { actual-cost: amount })
    )

    (ok true)
  )
)

;; Fund emergency pool (admin only)
(define-public (fund-emergency-pool (amount uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR-NOT-AUTHORIZED)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (var-set emergency-fund (+ (var-get emergency-fund) amount))
    (ok true)
  )
)

;; Read-only Functions

;; Get emergency repair details
(define-read-only (get-emergency-repair (emergency-id uint))
  (map-get? emergency-repairs { emergency-id: emergency-id })
)

;; Get contractor info
(define-read-only (get-emergency-contractor (contractor principal))
  (map-get? emergency-contractors { contractor: contractor })
)

;; Get contractor availability
(define-read-only (get-contractor-availability (contractor principal))
  (map-get? contractor-availability { contractor: contractor })
)

;; Get payment record
(define-read-only (get-payment-record (emergency-id uint))
  (map-get? payment-records { emergency-id: emergency-id })
)

;; Get emergency fund balance
(define-read-only (get-emergency-fund-balance)
  (var-get emergency-fund)
)

;; Check response time compliance
(define-read-only (check-response-compliance (emergency-id uint))
  (match (map-get? emergency-repairs { emergency-id: emergency-id })
    emergency
      (match (get assignment-time emergency)
        assignment-time
          (let
            (
              (response-time (- assignment-time (get report-time emergency)))
              (required-time (if (is-eq (get priority-level emergency) PRIORITY-CRITICAL)
                RESPONSE-CRITICAL
                (if (is-eq (get priority-level emergency) PRIORITY-HIGH)
                  RESPONSE-HIGH
                  (if (is-eq (get priority-level emergency) PRIORITY-MEDIUM)
                    RESPONSE-MEDIUM
                    RESPONSE-LOW
                  )
                )
              ))
            )
            (<= response-time (* required-time u60)) ;; Convert minutes to seconds
          )
        false
      )
    false
  )
)
