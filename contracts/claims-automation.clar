;; Claims Automation Contract
;; Automated insurance claims with oracle verification

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-POLICY-NOT-FOUND (err u101))
(define-constant ERR-CLAIM-EXISTS (err u102))
(define-constant ERR-INVALID-EVENT (err u103))
(define-constant ERR-ALREADY-PAID (err u104))

(define-data-var policy-counter uint u0)
(define-data-var claim-counter uint u0)

;; Policies
(define-map policies
  { policy-id: uint }
  {
    holder: principal,
    policy-type: (string-ascii 50),
    premium: uint,
    coverage: uint,
    active: bool,
    start-date: uint,
    end-date: uint
  }
)

;; Claims
(define-map claims
  { claim-id: uint }
  {
    policy-id: uint,
    claimant: principal,
    event-type: (string-ascii 50),
    event-data: (string-ascii 100),
    claim-amount: uint,
    filed-at: uint,
    status: (string-ascii 20),
    paid: bool
  }
)

;; Oracles
(define-map oracles
  { oracle: principal }
  { authorized: bool }
)

;; Event verifications
(define-map event-verifications
  { claim-id: uint }
  {
    verified: bool,
    verified-by: principal,
    verified-at: uint
  }
)

(define-private (is-oracle)
  (default-to false (get authorized (map-get? oracles { oracle: tx-sender })))
)

;; Create policy
(define-public (create-policy
    (policy-type (string-ascii 50))
    (premium uint)
    (coverage uint)
    (end-date uint)
  )
  (let
    ((new-id (+ (var-get policy-counter) u1)))
    (var-set policy-counter new-id)
    (map-set policies
      { policy-id: new-id }
      {
        holder: tx-sender,
        policy-type: policy-type,
        premium: premium,
        coverage: coverage,
        active: true,
        start-date: block-height,
        end-date: end-date
      }
    )
    (ok new-id)
  )
)

;; File claim
(define-public (file-claim
    (policy-id uint)
    (event-type (string-ascii 50))
    (event-data (string-ascii 100))
    (claim-amount uint)
  )
  (let
    (
      (policy (unwrap! (map-get? policies { policy-id: policy-id }) ERR-POLICY-NOT-FOUND))
      (new-claim-id (+ (var-get claim-counter) u1))
    )
    (asserts! (is-eq tx-sender (get holder policy)) ERR-NOT-AUTHORIZED)
    (asserts! (get active policy) ERR-POLICY-NOT-FOUND)
    (asserts! (<= claim-amount (get coverage policy)) ERR-INVALID-EVENT)
    (var-set claim-counter new-claim-id)
    (map-set claims
      { claim-id: new-claim-id }
      {
        policy-id: policy-id,
        claimant: tx-sender,
        event-type: event-type,
        event-data: event-data,
        claim-amount: claim-amount,
        filed-at: block-height,
        status: "pending",
        paid: false
      }
    )
    (ok new-claim-id)
  )
)

;; Verify event (oracle)
(define-public (verify-event (claim-id uint) (verified bool))
  (let
    ((claim (unwrap! (map-get? claims { claim-id: claim-id }) ERR-POLICY-NOT-FOUND)))
    (asserts! (is-oracle) ERR-NOT-AUTHORIZED)
    (map-set event-verifications
      { claim-id: claim-id }
      {
        verified: verified,
        verified-by: tx-sender,
        verified-at: block-height
      }
    )
    (map-set claims
      { claim-id: claim-id }
      (merge claim { status: (if verified "approved" "denied") })
    )
    (ok true)
  )
)

;; Process payout
(define-public (process-payout (claim-id uint))
  (let
    (
      (claim (unwrap! (map-get? claims { claim-id: claim-id }) ERR-POLICY-NOT-FOUND))
      (verification (unwrap! (map-get? event-verifications { claim-id: claim-id }) ERR-INVALID-EVENT))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (get verified verification) ERR-INVALID-EVENT)
    (asserts! (not (get paid claim)) ERR-ALREADY-PAID)
    (map-set claims
      { claim-id: claim-id }
      (merge claim { paid: true, status: "paid" })
    )
    (ok true)
  )
)

;; Add oracle
(define-public (add-oracle (oracle principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (map-set oracles { oracle: oracle } { authorized: true })
    (ok true)
  )
)

(define-read-only (get-policy (policy-id uint))
  (map-get? policies { policy-id: policy-id })
)

(define-read-only (get-claim (claim-id uint))
  (map-get? claims { claim-id: claim-id })
)

(define-read-only (get-verification (claim-id uint))
  (map-get? event-verifications { claim-id: claim-id })
)

(define-read-only (get-stats)
  (ok {
    total-policies: (var-get policy-counter),
    total-claims: (var-get claim-counter)
  })
)

;; Deactivate policy
(define-public (deactivate-policy (policy-id uint))
  (let
    ((policy (unwrap! (map-get? policies { policy-id: policy-id }) ERR-POLICY-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get holder policy)) ERR-NOT-AUTHORIZED)
    (map-set policies
      { policy-id: policy-id }
      (merge policy { active: false })
    )
    (ok true)
  )
)

;; Remove oracle
(define-public (remove-oracle (oracle principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (map-set oracles { oracle: oracle } { authorized: false })
    (ok true)
  )
)

;; Check if oracle is authorized
(define-read-only (is-oracle-authorized (oracle principal))
  (default-to false (get authorized (map-get? oracles { oracle: oracle })))
)
