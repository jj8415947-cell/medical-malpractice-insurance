;; Medical Malpractice Liability Coverage Platform

(define-map insurance-policies
  { policy-id: uint }
  {
    provider: principal,
    insured-entity: (string-ascii 100),
    coverage-amount: uint,
    premium-amount: uint,
    risk-score: uint,
    policy-status: (string-ascii 20),
    effective-date: uint,
    expiration-date: uint,
    is-active: bool
  }
)

(define-map malpractice-claims
  { claim-id: uint }
  {
    policy-id: uint,
    claimant: principal,
    incident-description: (string-ascii 300),
    claim-amount: uint,
    filing-date: uint,
    claim-status: (string-ascii 20),
    settlement-amount: uint,
    defense-assigned: bool
  }
)

(define-map risk-assessments
  { policy-id: uint, assessment-id: uint }
  {
    risk-factors: (string-ascii 200),
    specialty-type: (string-ascii 50),
    claims-history: uint,
    assessed-score: uint,
    assessment-date: uint
  }
)

(define-data-var policy-counter uint u0)
(define-data-var claim-counter uint u0)

(define-constant contract-owner tx-sender)
(define-constant err-unauthorized (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-amount (err u102))
(define-constant err-policy-expired (err u103))
(define-constant err-invalid-status (err u104))

(define-public (create-policy
  (insured-entity (string-ascii 100))
  (coverage-amount uint)
  (premium-amount uint)
  (risk-score uint)
  (effective-date uint)
  (expiration-date uint))
  (let
    (
      (new-id (+ (var-get policy-counter) u1))
    )
    (asserts! (> coverage-amount u0) err-invalid-amount)
    (asserts! (> expiration-date effective-date) err-invalid-status)
    (map-set insurance-policies
      { policy-id: new-id }
      {
        provider: tx-sender,
        insured-entity: insured-entity,
        coverage-amount: coverage-amount,
        premium-amount: premium-amount,
        risk-score: risk-score,
        policy-status: "active",
        effective-date: effective-date,
        expiration-date: expiration-date,
        is-active: true
      }
    )
    (var-set policy-counter new-id)
    (ok new-id)
  )
)

(define-public (file-claim
  (policy-id uint)
  (incident-description (string-ascii 300))
  (claim-amount uint)
  (filing-date uint))
  (let
    (
      (policy (unwrap! (map-get? insurance-policies { policy-id: policy-id }) err-not-found))
      (new-claim-id (+ (var-get claim-counter) u1))
    )
    (asserts! (get is-active policy) err-policy-expired)
    (asserts! (> claim-amount u0) err-invalid-amount)
    (asserts! (<= claim-amount (get coverage-amount policy)) err-invalid-amount)
    (map-set malpractice-claims
      { claim-id: new-claim-id }
      {
        policy-id: policy-id,
        claimant: tx-sender,
        incident-description: incident-description,
        claim-amount: claim-amount,
        filing-date: filing-date,
        claim-status: "pending",
        settlement-amount: u0,
        defense-assigned: false
      }
    )
    (var-set claim-counter new-claim-id)
    (ok new-claim-id)
  )
)

(define-public (assign-defense
  (claim-id uint))
  (let
    (
      (claim (unwrap! (map-get? malpractice-claims { claim-id: claim-id }) err-not-found))
      (policy (unwrap! (map-get? insurance-policies { policy-id: (get policy-id claim) }) err-not-found))
    )
    (asserts! (is-eq (get provider policy) tx-sender) err-unauthorized)
    (map-set malpractice-claims
      { claim-id: claim-id }
      (merge claim { defense-assigned: true, claim-status: "defense-assigned" })
    )
    (ok true)
  )
)

(define-public (settle-claim
  (claim-id uint)
  (settlement-amount uint))
  (let
    (
      (claim (unwrap! (map-get? malpractice-claims { claim-id: claim-id }) err-not-found))
      (policy (unwrap! (map-get? insurance-policies { policy-id: (get policy-id claim) }) err-not-found))
    )
    (asserts! (is-eq (get provider policy) tx-sender) err-unauthorized)
    (asserts! (<= settlement-amount (get coverage-amount policy)) err-invalid-amount)
    (map-set malpractice-claims
      { claim-id: claim-id }
      (merge claim { settlement-amount: settlement-amount, claim-status: "settled" })
    )
    (ok true)
  )
)

(define-public (update-risk-assessment
  (policy-id uint)
  (assessment-id uint)
  (risk-factors (string-ascii 200))
  (specialty-type (string-ascii 50))
  (claims-history uint)
  (assessed-score uint)
  (assessment-date uint))
  (let
    (
      (policy (unwrap! (map-get? insurance-policies { policy-id: policy-id }) err-not-found))
    )
    (asserts! (is-eq (get provider policy) tx-sender) err-unauthorized)
    (map-set risk-assessments
      { policy-id: policy-id, assessment-id: assessment-id }
      {
        risk-factors: risk-factors,
        specialty-type: specialty-type,
        claims-history: claims-history,
        assessed-score: assessed-score,
        assessment-date: assessment-date
      }
    )
    (ok true)
  )
)

(define-public (update-policy-status
  (policy-id uint)
  (new-status (string-ascii 20)))
  (let
    (
      (policy (unwrap! (map-get? insurance-policies { policy-id: policy-id }) err-not-found))
    )
    (asserts! (is-eq (get provider policy) tx-sender) err-unauthorized)
    (map-set insurance-policies
      { policy-id: policy-id }
      (merge policy { policy-status: new-status })
    )
    (ok true)
  )
)

(define-read-only (get-policy (policy-id uint))
  (map-get? insurance-policies { policy-id: policy-id })
)

(define-read-only (get-claim (claim-id uint))
  (map-get? malpractice-claims { claim-id: claim-id })
)

(define-read-only (get-risk-assessment (policy-id uint) (assessment-id uint))
  (map-get? risk-assessments { policy-id: policy-id, assessment-id: assessment-id })
)

(define-read-only (get-policy-count)
  (ok (var-get policy-counter))
)

(define-read-only (get-claim-count)
  (ok (var-get claim-counter))
)


;; title: liability-coverage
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

