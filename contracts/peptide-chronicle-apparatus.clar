;; peptide-chronicle-apparatus - Protein chain metaphor for linked data
;; Status codes for operational responses
(define-constant STATUS_ADMIN_RESTRICTED (err u400))
(define-constant STATUS_ENTRY_MISSING (err u401))
(define-constant STATUS_ENTRY_COLLISION (err u402))
(define-constant STATUS_PAYLOAD_BOUNDS_ERROR (err u403))
(define-constant STATUS_METRIC_OUT_OF_RANGE (err u404))
(define-constant STATUS_FORBIDDEN_ACTION (err u405))
(define-constant STATUS_PRACTITIONER_UNAUTHORIZED (err u406))
(define-constant STATUS_LABEL_VALIDATION_FAILED (err u407))
(define-constant STATUS_PRIVILEGE_INSUFFICIENT (err u408))

;; Aggregate entry counter
(define-data-var aggregate-entry-counter uint u0)


;; Primary system controller
(define-constant system-controller tx-sender)

;; Primary storage for healthcare documentation
(define-map healthcare-vault
  { entry-identifier: uint }
  {
    subject-designation: (string-ascii 64),
    supervising-practitioner: principal,
    metric-value: uint,
    inception-height: uint,
    diagnostic-summary: (string-ascii 128),
    metadata-labels: (list 10 (string-ascii 32))
  }
)

;; Permission matrix for vault entries
(define-map permission-matrix
  { entry-identifier: uint, requesting-party: principal }
  { permission-granted: bool }
)



;; Modifies existing vault entry
(define-public (modify-vault-entry 
  (entry-identifier uint)
  (updated-subject-designation (string-ascii 64))
  (updated-metric-value uint)
  (updated-diagnostic-summary (string-ascii 128))
  (updated-metadata-labels (list 10 (string-ascii 32)))
)
  (let
    (
      (stored-entry (unwrap! (map-get? healthcare-vault { entry-identifier: entry-identifier }) STATUS_ENTRY_MISSING))
    )
    ;; Authority and input validation
    (asserts! (entry-is-present? entry-identifier) STATUS_ENTRY_MISSING)
    (asserts! (is-eq (get supervising-practitioner stored-entry) tx-sender) STATUS_FORBIDDEN_ACTION)
    (asserts! (> (len updated-subject-designation) u0) STATUS_PAYLOAD_BOUNDS_ERROR)
    (asserts! (< (len updated-subject-designation) u65) STATUS_PAYLOAD_BOUNDS_ERROR)
    (asserts! (> updated-metric-value u0) STATUS_METRIC_OUT_OF_RANGE)
    (asserts! (< updated-metric-value u1000000000) STATUS_METRIC_OUT_OF_RANGE)
    (asserts! (> (len updated-diagnostic-summary) u0) STATUS_PAYLOAD_BOUNDS_ERROR)
    (asserts! (< (len updated-diagnostic-summary) u129) STATUS_PAYLOAD_BOUNDS_ERROR)
    (asserts! (validate-label-collection updated-metadata-labels) STATUS_LABEL_VALIDATION_FAILED)

    ;; Execute modification
    (map-set healthcare-vault
      { entry-identifier: entry-identifier }
      (merge stored-entry { 
        subject-designation: updated-subject-designation, 
        metric-value: updated-metric-value, 
        diagnostic-summary: updated-diagnostic-summary, 
        metadata-labels: updated-metadata-labels 
      })
    )
    (ok true)
  )
)

;; Authorizes party access to entry
(define-public (authorize-party-access (entry-identifier uint) (party-principal principal))
  (let
    (
      (vault-entry (unwrap! (map-get? healthcare-vault { entry-identifier: entry-identifier }) STATUS_ENTRY_MISSING))
    )
    ;; Confirm supervision authority
    (asserts! (is-eq (get supervising-practitioner vault-entry) tx-sender) STATUS_FORBIDDEN_ACTION)

    (ok true)
  )
)

;; Transfers supervision to another practitioner
(define-public (transfer-supervision (entry-identifier uint) (successor-practitioner principal))
  (let
    (
      (existing-entry (unwrap! (map-get? healthcare-vault { entry-identifier: entry-identifier }) STATUS_ENTRY_MISSING))
    )
    ;; Validate transfer authority
    (asserts! (entry-is-present? entry-identifier) STATUS_ENTRY_MISSING)
    (asserts! (is-eq (get supervising-practitioner existing-entry) tx-sender) STATUS_FORBIDDEN_ACTION)

    ;; Execute transfer
    (map-set healthcare-vault
      { entry-identifier: entry-identifier }
      (merge existing-entry { supervising-practitioner: successor-practitioner })
    )
    (ok true)
  )
)

;; Validates practitioner supervision across multiple entries
(define-public (validate-supervision-scope 
  (practitioner-principal principal) 
  (entry-identifiers (list 10 uint))
  (threshold-count uint)
)
  (let
    (
      (supervision-tally (fold tally-supervised-entries entry-identifiers u0))
      (entries-examined (len entry-identifiers))
    )
    ;; Parameter validation
    (asserts! (> (len entry-identifiers) u0) STATUS_PAYLOAD_BOUNDS_ERROR)
    (asserts! (<= (len entry-identifiers) u10) STATUS_PAYLOAD_BOUNDS_ERROR)
    (asserts! (> threshold-count u0) STATUS_METRIC_OUT_OF_RANGE)
    (asserts! (<= threshold-count (len entry-identifiers)) STATUS_METRIC_OUT_OF_RANGE)

    ;; Authorization check
    (asserts! (or
      (is-eq tx-sender practitioner-principal)
      (is-eq tx-sender system-controller)
    ) STATUS_FORBIDDEN_ACTION)

    ;; Threshold verification
    (asserts! (>= supervision-tally threshold-count) STATUS_PRACTITIONER_UNAUTHORIZED)

    (ok {
      physician: practitioner-principal,
      authorized-records: supervision-tally,
      total-records-checked: entries-examined,
      authority-percentage: (/ (* supervision-tally u100) entries-examined),
      validation-block: block-height
    })
  )
)

;; Verification utilities

;; Confirms entry presence in vault
(define-private (entry-is-present? (entry-identifier uint))
  (is-some (map-get? healthcare-vault { entry-identifier: entry-identifier }))
)

;; Confirms practitioner supervision rights
(define-private (practitioner-supervises? (entry-identifier uint) (practitioner-principal principal))
  (match (map-get? healthcare-vault { entry-identifier: entry-identifier })
    vault-entry (is-eq (get supervising-practitioner vault-entry) practitioner-principal)
    false
  )
)

;; Extracts metric value from vault entry
(define-private (extract-entry-metric (entry-identifier uint))
  (default-to u0
    (get metric-value
      (map-get? healthcare-vault { entry-identifier: entry-identifier })
    )
  )
)

;; Validates individual metadata label structure
(define-private (label-structure-valid? (label (string-ascii 32)))
  (and 
    (> (len label) u0)
    (< (len label) u33)
  )
)

;; Validates complete metadata label collection
(define-private (validate-label-collection (labels (list 10 (string-ascii 32))))
  (and
    (> (len labels) u0)
    (<= (len labels) u10)
    (is-eq (len (filter label-structure-valid? labels)) (len labels))
  )
)

;; Counts supervised entries for practitioner
(define-private (tally-supervised-entries (entry-identifier uint) (running-total uint))
  (match (map-get? healthcare-vault { entry-identifier: entry-identifier })
    vault-entry
      (if (is-eq (get supervising-practitioner vault-entry) tx-sender)
        (+ running-total u1)
        running-total
      )
    running-total
  )
)

;; Core operational functions

;; Establishes new vault entry
(define-public (establish-vault-entry 
  (subject-designation (string-ascii 64))
  (metric-value uint)
  (diagnostic-summary (string-ascii 128))
  (metadata-labels (list 10 (string-ascii 32)))
)
  (let
    (
      (next-entry-identifier (+ (var-get aggregate-entry-counter) u1))
    )
    ;; Boundary and format validation
    (asserts! (> (len subject-designation) u0) STATUS_PAYLOAD_BOUNDS_ERROR)
    (asserts! (< (len subject-designation) u65) STATUS_PAYLOAD_BOUNDS_ERROR)
    (asserts! (> metric-value u0) STATUS_METRIC_OUT_OF_RANGE)
    (asserts! (< metric-value u1000000000) STATUS_METRIC_OUT_OF_RANGE)
    (asserts! (> (len diagnostic-summary) u0) STATUS_PAYLOAD_BOUNDS_ERROR)
    (asserts! (< (len diagnostic-summary) u129) STATUS_PAYLOAD_BOUNDS_ERROR)
    (asserts! (validate-label-collection metadata-labels) STATUS_LABEL_VALIDATION_FAILED)

    ;; Persist entry to vault
    (map-insert healthcare-vault
      { entry-identifier: next-entry-identifier }
      {
        subject-designation: subject-designation,
        supervising-practitioner: tx-sender,
        metric-value: metric-value,
        inception-height: block-height,
        diagnostic-summary: diagnostic-summary,
        metadata-labels: metadata-labels
      }
    )

    ;; Establish initial permission
    (map-insert permission-matrix
      { entry-identifier: next-entry-identifier, requesting-party: tx-sender }
      { permission-granted: true }
    )

    ;; Increment global counter
    (var-set aggregate-entry-counter next-entry-identifier)
    (ok next-entry-identifier)
  )
)
;; Confirms entry integrity and ownership
(define-public (confirm-entry-integrity (entry-identifier uint) (anticipated-metric uint) (anticipated-practitioner principal))
  (let
    (
      (vault-entry (unwrap! (map-get? healthcare-vault { entry-identifier: entry-identifier }) STATUS_ENTRY_MISSING))
      (stored-metric (get metric-value vault-entry))
      (stored-practitioner (get supervising-practitioner vault-entry))
      (stored-height (get inception-height vault-entry))
    )
    ;; Input parameter validation
    (asserts! (entry-is-present? entry-identifier) STATUS_ENTRY_MISSING)
    (asserts! (> anticipated-metric u0) STATUS_METRIC_OUT_OF_RANGE)
    (asserts! (< anticipated-metric u1000000000) STATUS_METRIC_OUT_OF_RANGE)

    ;; Integrity verification
    (asserts! (is-eq stored-metric anticipated-metric) STATUS_METRIC_OUT_OF_RANGE)
    (asserts! (is-eq stored-practitioner anticipated-practitioner) STATUS_PRACTITIONER_UNAUTHORIZED)
    (asserts! (>= stored-height u1) STATUS_PAYLOAD_BOUNDS_ERROR)

    ;; Access legitimacy check
    (asserts! (or 
      (is-eq tx-sender stored-practitioner)
      (is-some (map-get? permission-matrix { entry-identifier: entry-identifier, requesting-party: tx-sender }))
    ) STATUS_FORBIDDEN_ACTION)

    (ok {
      verified: true,
      magnitude: stored-metric,
      physician: stored-practitioner,
      creation-block: stored-height
    })
  )
)


