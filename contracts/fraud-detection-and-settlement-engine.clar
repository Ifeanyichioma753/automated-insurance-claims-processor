;; Fraud Detection and Settlement Engine
;; Manages fraud detection, pattern analysis, and automated claim settlements

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-CLAIM-NOT-FOUND (err u201))
(define-constant ERR-INVALID-AMOUNT (err u202))
(define-constant ERR-FRAUD-DETECTED (err u203))
(define-constant ERR-INSUFFICIENT-BALANCE (err u204))
(define-constant ERR-INVALID-STATUS (err u205))
(define-constant ERR-SETTLEMENT-FAILED (err u206))
(define-constant ERR-ALREADY-SETTLED (err u207))
(define-constant ERR-CASE-NOT-FOUND (err u208))
(define-constant ERR-INVALID-SCORE (err u209))

;; Fraud risk levels
(define-constant RISK-LOW u1)
(define-constant RISK-MEDIUM u2)
(define-constant RISK-HIGH u3)
(define-constant RISK-CRITICAL u4)

;; Settlement status
(define-constant SETTLEMENT-PENDING u1)
(define-constant SETTLEMENT-APPROVED u2)
(define-constant SETTLEMENT-REJECTED u3)
(define-constant SETTLEMENT-PAID u4)
(define-constant SETTLEMENT-ESCALATED u5)

;; Fraud indicators
(define-constant INDICATOR-INCONSISTENT-DATA u1)
(define-constant INDICATOR-STAGED-ACCIDENT u2)
(define-constant INDICATOR-SUSPICIOUS-PATTERN u3)
(define-constant INDICATOR-DUPLICATE-CLAIM u4)
(define-constant INDICATOR-EXAGGERATED-DAMAGE u5)

;; Data Variables
(define-data-var fraud-case-counter uint u0)
(define-data-var settlement-counter uint u0)
(define-data-var total-fraud-detected uint u0)
(define-data-var total-amount-saved uint u0)
(define-data-var fraud-detection-threshold uint u70)

;; Data Maps
(define-map fraud-cases
  uint
  {
    claim-id: uint,
    fraud-score: uint,
    risk-level: uint,
    indicators: (list 10 uint),
    detected-date: uint,
    investigator: principal,
    notes: (string-ascii 500),
    confirmed: bool
  }
)

(define-map settlements
  uint
  {
    claim-id: uint,
    settlement-amount: uint,
    approved-amount: uint,
    status: uint,
    approved-by: (optional principal),
    approval-date: (optional uint),
    payment-date: (optional uint),
    beneficiary: principal,
    reason: (string-ascii 300)
  }
)

(define-map claim-fraud-history
  uint
  (list 5 uint)
)

(define-map historical-patterns
  principal
  {
    total-claims: uint,
    fraud-claims: uint,
    total-claimed: uint,
    total-paid: uint,
    last-claim-date: uint,
    risk-score: uint
  }
)

(define-map escalated-cases
  uint
  {
    fraud-case-id: uint,
    escalation-date: uint,
    assigned-adjuster: (optional principal),
    priority: uint,
    resolution-deadline: uint,
    resolved: bool
  }
)

(define-map settlement-vault
  principal
  uint
)

;; Public Functions

;; Analyze claim for fraud indicators
(define-public (analyze-fraud (claim-id uint) (indicators (list 10 uint)) (notes (string-ascii 500)))
  (let
    (
      (fraud-case-id (+ (var-get fraud-case-counter) u1))
      (fraud-score (calculate-fraud-score indicators))
      (risk-level (determine-risk-level fraud-score))
      (existing-history (default-to (list ) (map-get? claim-fraud-history claim-id)))
    )
    (asserts! (> (len indicators) u0) ERR-INVALID-STATUS)
    
    (map-set fraud-cases fraud-case-id
      {
        claim-id: claim-id,
        fraud-score: fraud-score,
        risk-level: risk-level,
        indicators: indicators,
        detected-date: stacks-block-height,
        investigator: tx-sender,
        notes: notes,
        confirmed: false
      }
    )
    
    (map-set claim-fraud-history claim-id 
      (unwrap-panic (as-max-len? (append existing-history fraud-case-id) u5)))
    
    (if (>= fraud-score (var-get fraud-detection-threshold))
      (var-set total-fraud-detected (+ (var-get total-fraud-detected) u1))
      true
    )
    
    (var-set fraud-case-counter fraud-case-id)
    (ok {fraud-case-id: fraud-case-id, fraud-score: fraud-score, risk-level: risk-level})
  )
)

;; Calculate settlement amount based on claim data
(define-public (calculate-settlement (claim-id uint) (requested-amount uint) (policy-coverage uint) (damage-assessment uint))
  (let
    (
      (settlement-id (+ (var-get settlement-counter) u1))
      (fraud-history (default-to (list ) (map-get? claim-fraud-history claim-id)))
      (has-fraud-concerns (> (len fraud-history) u0))
      (approved-amount (if has-fraud-concerns
                         (/ (* damage-assessment u80) u100)
                         damage-assessment))
      (final-amount (if (> approved-amount policy-coverage)
                      policy-coverage
                      approved-amount))
    )
    (asserts! (> requested-amount u0) ERR-INVALID-AMOUNT)
    (asserts! (> policy-coverage u0) ERR-INVALID-AMOUNT)
    
    (map-set settlements settlement-id
      {
        claim-id: claim-id,
        settlement-amount: requested-amount,
        approved-amount: final-amount,
        status: SETTLEMENT-PENDING,
        approved-by: none,
        approval-date: none,
        payment-date: none,
        beneficiary: tx-sender,
        reason: "Automated calculation based on damage assessment"
      }
    )
    
    (var-set settlement-counter settlement-id)
    (ok {settlement-id: settlement-id, approved-amount: final-amount})
  )
)

;; Approve settlement for payment
(define-public (approve-settlement (settlement-id uint))
  (let
    (
      (settlement (unwrap! (map-get? settlements settlement-id) ERR-CLAIM-NOT-FOUND))
    )
    (asserts! (is-eq (get status settlement) SETTLEMENT-PENDING) ERR-INVALID-STATUS)
    
    (map-set settlements settlement-id
      (merge settlement {
        status: SETTLEMENT-APPROVED,
        approved-by: (some tx-sender),
        approval-date: (some stacks-block-height)
      })
    )
    
    (ok true)
  )
)

;; Process payment for approved settlement
(define-public (process-payment (settlement-id uint))
  (let
    (
      (settlement (unwrap! (map-get? settlements settlement-id) ERR-CLAIM-NOT-FOUND))
      (amount (get approved-amount settlement))
      (beneficiary (get beneficiary settlement))
    )
    (asserts! (is-eq (get status settlement) SETTLEMENT-APPROVED) ERR-INVALID-STATUS)
    (asserts! (is-none (get payment-date settlement)) ERR-ALREADY-SETTLED)
    
    (map-set settlements settlement-id
      (merge settlement {
        status: SETTLEMENT-PAID,
        payment-date: (some stacks-block-height)
      })
    )
    
    (let
      (
        (current-balance (default-to u0 (map-get? settlement-vault beneficiary)))
      )
      (map-set settlement-vault beneficiary (+ current-balance amount))
      (unwrap-panic (update-claimant-history beneficiary amount false))
    )
    
    (ok amount)
  )
)

;; Escalate complex or high-risk case to human adjuster
(define-public (escalate-case (fraud-case-id uint) (priority uint) (deadline uint))
  (let
    (
      (fraud-case (unwrap! (map-get? fraud-cases fraud-case-id) ERR-CASE-NOT-FOUND))
    )
    (asserts! (>= (get fraud-score fraud-case) (var-get fraud-detection-threshold)) ERR-INVALID-STATUS)
    (asserts! (or (is-eq priority u1) (is-eq priority u2) (is-eq priority u3)) ERR-INVALID-STATUS)
    
    (map-set escalated-cases fraud-case-id
      {
        fraud-case-id: fraud-case-id,
        escalation-date: stacks-block-height,
        assigned-adjuster: none,
        priority: priority,
        resolution-deadline: deadline,
        resolved: false
      }
    )
    
    (ok true)
  )
)

;; Assign escalated case to adjuster
(define-public (assign-to-adjuster (fraud-case-id uint) (adjuster principal))
  (let
    (
      (escalated (unwrap! (map-get? escalated-cases fraud-case-id) ERR-CASE-NOT-FOUND))
    )
    (asserts! (not (get resolved escalated)) ERR-INVALID-STATUS)
    
    (map-set escalated-cases fraud-case-id
      (merge escalated { assigned-adjuster: (some adjuster) })
    )
    
    (ok true)
  )
)

;; Confirm fraud case
(define-public (confirm-fraud (fraud-case-id uint) (is-fraud bool) (saved-amount uint))
  (let
    (
      (fraud-case (unwrap! (map-get? fraud-cases fraud-case-id) ERR-CASE-NOT-FOUND))
    )
    (map-set fraud-cases fraud-case-id
      (merge fraud-case { confirmed: is-fraud })
    )
    
    (if is-fraud
      (begin
        (var-set total-amount-saved (+ (var-get total-amount-saved) saved-amount))
        (ok true)
      )
      (ok false)
    )
  )
)

;; Update claimant historical pattern
(define-public (update-claimant-history (claimant principal) (claim-amount uint) (is-fraud bool))
  (let
    (
      (current-history (default-to 
        {total-claims: u0, fraud-claims: u0, total-claimed: u0, total-paid: u0, last-claim-date: u0, risk-score: u0}
        (map-get? historical-patterns claimant)))
      (new-total-claims (+ (get total-claims current-history) u1))
      (new-fraud-claims (if is-fraud (+ (get fraud-claims current-history) u1) (get fraud-claims current-history)))
      (new-total-claimed (+ (get total-claimed current-history) claim-amount))
      (new-total-paid (if is-fraud (get total-paid current-history) (+ (get total-paid current-history) claim-amount)))
      (new-risk-score (if (> new-total-claims u0)
                        (/ (* new-fraud-claims u100) new-total-claims)
                        u0))
    )
    (map-set historical-patterns claimant
      {
        total-claims: new-total-claims,
        fraud-claims: new-fraud-claims,
        total-claimed: new-total-claimed,
        total-paid: new-total-paid,
        last-claim-date: stacks-block-height,
        risk-score: new-risk-score
      }
    )
    
    (ok true)
  )
)

;; Reject settlement
(define-public (reject-settlement (settlement-id uint) (reason (string-ascii 300)))
  (let
    (
      (settlement (unwrap! (map-get? settlements settlement-id) ERR-CLAIM-NOT-FOUND))
    )
    (map-set settlements settlement-id
      (merge settlement {
        status: SETTLEMENT-REJECTED,
        reason: reason
      })
    )
    
    (ok true)
  )
)

;; Withdraw settled funds
(define-public (withdraw-settlement (amount uint))
  (let
    (
      (balance (default-to u0 (map-get? settlement-vault tx-sender)))
    )
    (asserts! (>= balance amount) ERR-INSUFFICIENT-BALANCE)
    
    (map-set settlement-vault tx-sender (- balance amount))
    (ok amount)
  )
)

;; Read-only Functions

;; Get fraud case details
(define-read-only (get-fraud-case (fraud-case-id uint))
  (ok (map-get? fraud-cases fraud-case-id))
)

;; Get settlement details
(define-read-only (get-settlement (settlement-id uint))
  (ok (map-get? settlements settlement-id))
)

;; Get claim fraud history
(define-read-only (get-claim-fraud-history (claim-id uint))
  (ok (map-get? claim-fraud-history claim-id))
)

;; Get claimant historical patterns
(define-read-only (get-claimant-history (claimant principal))
  (ok (map-get? historical-patterns claimant))
)

;; Get escalated case details
(define-read-only (get-escalated-case (fraud-case-id uint))
  (ok (map-get? escalated-cases fraud-case-id))
)

;; Get settlement vault balance
(define-read-only (get-vault-balance (beneficiary principal))
  (ok (default-to u0 (map-get? settlement-vault beneficiary)))
)

;; Get total fraud statistics
(define-read-only (get-fraud-statistics)
  (ok {
    total-fraud-detected: (var-get total-fraud-detected),
    total-amount-saved: (var-get total-amount-saved),
    fraud-case-counter: (var-get fraud-case-counter),
    settlement-counter: (var-get settlement-counter)
  })
)

;; Private Functions

;; Calculate fraud score based on indicators
(define-private (calculate-fraud-score (indicators (list 10 uint)))
  (let
    (
      (indicator-count (len indicators))
      (base-score (* indicator-count u15))
    )
    (if (> base-score u100) u100 base-score)
  )
)

;; Determine risk level from fraud score
(define-private (determine-risk-level (fraud-score uint))
  (if (>= fraud-score u90)
    RISK-CRITICAL
    (if (>= fraud-score u70)
      RISK-HIGH
      (if (>= fraud-score u40)
        RISK-MEDIUM
        RISK-LOW
      )
    )
  )
)

