;; Multi-Document Claims Analyzer
;; Handles comprehensive insurance claim data extraction, validation, and assessment

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-CLAIM-NOT-FOUND (err u101))
(define-constant ERR-INVALID-CLAIM-TYPE (err u102))
(define-constant ERR-INVALID-AMOUNT (err u103))
(define-constant ERR-CLAIM-ALREADY-EXISTS (err u104))
(define-constant ERR-INVALID-STATUS (err u105))
(define-constant ERR-DOCUMENT-NOT-FOUND (err u106))
(define-constant ERR-POLICY-NOT-FOUND (err u107))
(define-constant ERR-POLICY-EXPIRED (err u108))
(define-constant ERR-COVERAGE-EXCEEDED (err u109))

;; Claim types
(define-constant CLAIM-TYPE-AUTO u1)
(define-constant CLAIM-TYPE-HOME u2)
(define-constant CLAIM-TYPE-HEALTH u3)
(define-constant CLAIM-TYPE-LIFE u4)

;; Claim status
(define-constant STATUS-SUBMITTED u1)
(define-constant STATUS-ANALYZING u2)
(define-constant STATUS-VALIDATED u3)
(define-constant STATUS-REJECTED u4)

;; Document types
(define-constant DOC-TYPE-PHOTO u1)
(define-constant DOC-TYPE-VIDEO u2)
(define-constant DOC-TYPE-MEDICAL u3)
(define-constant DOC-TYPE-POLICE-REPORT u4)
(define-constant DOC-TYPE-POLICY u5)

;; Data Variables
(define-data-var claim-counter uint u0)
(define-data-var document-counter uint u0)
(define-data-var policy-counter uint u0)

;; Data Maps
(define-map claims
  uint
  {
    claimant: principal,
    policy-id: uint,
    claim-type: uint,
    incident-date: uint,
    submission-date: uint,
    estimated-amount: uint,
    damage-severity: uint,
    status: uint,
    description: (string-ascii 500),
    validated: bool
  }
)

(define-map documents
  uint
  {
    claim-id: uint,
    document-type: uint,
    document-hash: (buff 32),
    uploaded-date: uint,
    verified: bool,
    extracted-data: (string-ascii 1000)
  }
)

(define-map policies
  uint
  {
    policy-holder: principal,
    policy-type: uint,
    coverage-amount: uint,
    start-date: uint,
    end-date: uint,
    premium-amount: uint,
    active: bool
  }
)

(define-map claim-documents
  uint
  (list 20 uint)
)

(define-map policy-claims
  uint
  (list 50 uint)
)

(define-map damage-assessments
  uint
  {
    claim-id: uint,
    damage-type: (string-ascii 100),
    severity-score: uint,
    repair-cost: uint,
    replacement-cost: uint,
    assessed-by: principal,
    assessment-date: uint
  }
)

;; Public Functions

;; Create a new insurance policy
(define-public (create-policy (policy-type uint) (coverage-amount uint) (start-date uint) (end-date uint) (premium-amount uint))
  (let
    (
      (policy-id (+ (var-get policy-counter) u1))
    )
    (asserts! (> coverage-amount u0) ERR-INVALID-AMOUNT)
    (asserts! (< start-date end-date) ERR-INVALID-STATUS)
    (asserts! (or (is-eq policy-type CLAIM-TYPE-AUTO)
                  (is-eq policy-type CLAIM-TYPE-HOME)
                  (is-eq policy-type CLAIM-TYPE-HEALTH)
                  (is-eq policy-type CLAIM-TYPE-LIFE)) ERR-INVALID-CLAIM-TYPE)
    
    (map-set policies policy-id
      {
        policy-holder: tx-sender,
        policy-type: policy-type,
        coverage-amount: coverage-amount,
        start-date: start-date,
        end-date: end-date,
        premium-amount: premium-amount,
        active: true
      }
    )
    
    (var-set policy-counter policy-id)
    (ok policy-id)
  )
)

;; Submit a new claim
(define-public (submit-claim (policy-id uint) (claim-type uint) (incident-date uint) (estimated-amount uint) (description (string-ascii 500)))
  (let
    (
      (claim-id (+ (var-get claim-counter) u1))
      (policy (unwrap! (map-get? policies policy-id) ERR-POLICY-NOT-FOUND))
      (current-time stacks-block-height)
    )
    (asserts! (is-eq (get policy-holder policy) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (get active policy) ERR-POLICY-EXPIRED)
    (asserts! (< incident-date current-time) ERR-INVALID-STATUS)
    (asserts! (> estimated-amount u0) ERR-INVALID-AMOUNT)
    (asserts! (<= estimated-amount (get coverage-amount policy)) ERR-COVERAGE-EXCEEDED)
    (asserts! (is-eq claim-type (get policy-type policy)) ERR-INVALID-CLAIM-TYPE)
    
    (map-set claims claim-id
      {
        claimant: tx-sender,
        policy-id: policy-id,
        claim-type: claim-type,
        incident-date: incident-date,
        submission-date: current-time,
        estimated-amount: estimated-amount,
        damage-severity: u0,
        status: STATUS-SUBMITTED,
        description: description,
        validated: false
      }
    )
    
    (map-set claim-documents claim-id (list ))
    
    (let
      (
        (existing-claims (default-to (list ) (map-get? policy-claims policy-id)))
      )
      (map-set policy-claims policy-id (unwrap-panic (as-max-len? (append existing-claims claim-id) u50)))
    )
    
    (var-set claim-counter claim-id)
    (ok claim-id)
  )
)

;; Upload document for a claim
(define-public (upload-document (claim-id uint) (document-type uint) (document-hash (buff 32)) (extracted-data (string-ascii 1000)))
  (let
    (
      (claim (unwrap! (map-get? claims claim-id) ERR-CLAIM-NOT-FOUND))
      (document-id (+ (var-get document-counter) u1))
      (existing-docs (default-to (list ) (map-get? claim-documents claim-id)))
    )
    (asserts! (is-eq (get claimant claim) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (or (is-eq document-type DOC-TYPE-PHOTO)
                  (is-eq document-type DOC-TYPE-VIDEO)
                  (is-eq document-type DOC-TYPE-MEDICAL)
                  (is-eq document-type DOC-TYPE-POLICE-REPORT)
                  (is-eq document-type DOC-TYPE-POLICY)) ERR-INVALID-STATUS)
    
    (map-set documents document-id
      {
        claim-id: claim-id,
        document-type: document-type,
        document-hash: document-hash,
        uploaded-date: stacks-block-height,
        verified: false,
        extracted-data: extracted-data
      }
    )
    
    (map-set claim-documents claim-id (unwrap-panic (as-max-len? (append existing-docs document-id) u20)))
    (map-set claims claim-id (merge claim { status: STATUS-ANALYZING }))
    
    (var-set document-counter document-id)
    (ok document-id)
  )
)

;; Verify and extract document data
(define-public (verify-document (document-id uint))
  (let
    (
      (document (unwrap! (map-get? documents document-id) ERR-DOCUMENT-NOT-FOUND))
    )
    (map-set documents document-id (merge document { verified: true }))
    (ok true)
  )
)

;; Assess damage and estimate costs
(define-public (assess-damage (claim-id uint) (damage-type (string-ascii 100)) (severity-score uint) (repair-cost uint) (replacement-cost uint))
  (let
    (
      (claim (unwrap! (map-get? claims claim-id) ERR-CLAIM-NOT-FOUND))
    )
    (asserts! (> severity-score u0) ERR-INVALID-AMOUNT)
    (asserts! (<= severity-score u100) ERR-INVALID-AMOUNT)
    (asserts! (> repair-cost u0) ERR-INVALID-AMOUNT)
    
    (map-set damage-assessments claim-id
      {
        claim-id: claim-id,
        damage-type: damage-type,
        severity-score: severity-score,
        repair-cost: repair-cost,
        replacement-cost: replacement-cost,
        assessed-by: tx-sender,
        assessment-date: stacks-block-height
      }
    )
    
    (map-set claims claim-id (merge claim { damage-severity: severity-score }))
    (ok true)
  )
)

;; Validate claim based on all collected data
(define-public (validate-claim (claim-id uint))
  (let
    (
      (claim (unwrap! (map-get? claims claim-id) ERR-CLAIM-NOT-FOUND))
      (claim-docs (default-to (list ) (map-get? claim-documents claim-id)))
      (assessment (map-get? damage-assessments claim-id))
    )
    (asserts! (> (len claim-docs) u0) ERR-DOCUMENT-NOT-FOUND)
    (asserts! (is-some assessment) ERR-INVALID-STATUS)
    
    (map-set claims claim-id (merge claim { status: STATUS-VALIDATED, validated: true }))
    (ok true)
  )
)

;; Update claim status
(define-public (update-claim-status (claim-id uint) (new-status uint))
  (let
    (
      (claim (unwrap! (map-get? claims claim-id) ERR-CLAIM-NOT-FOUND))
    )
    (asserts! (is-eq (get claimant claim) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (or (is-eq new-status STATUS-SUBMITTED)
                  (is-eq new-status STATUS-ANALYZING)
                  (is-eq new-status STATUS-VALIDATED)
                  (is-eq new-status STATUS-REJECTED)) ERR-INVALID-STATUS)
    
    (map-set claims claim-id (merge claim { status: new-status }))
    (ok true)
  )
)

;; Read-only Functions

;; Get claim details
(define-read-only (get-claim (claim-id uint))
  (ok (map-get? claims claim-id))
)

;; Get policy details
(define-read-only (get-policy (policy-id uint))
  (ok (map-get? policies policy-id))
)

;; Get document details
(define-read-only (get-document (document-id uint))
  (ok (map-get? documents document-id))
)

;; Get damage assessment
(define-read-only (get-damage-assessment (claim-id uint))
  (ok (map-get? damage-assessments claim-id))
)

;; Get claim documents
(define-read-only (get-claim-documents (claim-id uint))
  (ok (map-get? claim-documents claim-id))
)

;; Get policy claims
(define-read-only (get-policy-claims (policy-id uint))
  (ok (map-get? policy-claims policy-id))
)

;; Get total claims count
(define-read-only (get-claim-counter)
  (ok (var-get claim-counter))
)

;; Get total documents count
(define-read-only (get-document-counter)
  (ok (var-get document-counter))
)

;; Get total policies count
(define-read-only (get-policy-counter)
  (ok (var-get policy-counter))
)

