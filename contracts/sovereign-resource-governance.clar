;; sovereign-proprietorship-hub

;; Operation failure codes for transaction validation
(define-constant ERR_RECORD_MISSING (err u301))
(define-constant ERR_RECORD_DUPLICATE (err u302))
(define-constant ERR_LABEL_MALFORMED (err u303))
(define-constant ERR_QUANTITY_BOUNDS (err u304))
(define-constant ERR_UNAUTHORIZED_ACTION (err u305))
(define-constant ERR_COORDINATES_REJECTED (err u306))
(define-constant ERR_TRANSACTION_BLOCKED (err u307))
(define-constant ERR_CLEARANCE_INSUFFICIENT (err u308))
(define-constant ERR_AUTHENTICATION_FAILURE (err u309))
(define-constant ERR_PRINCIPAL_MALFORMED (err u310))
(define-constant ERR_MONITOR_ACTIVE (err u311))
(define-constant ERR_MONITOR_ABSENT (err u312))

;; Primary authority controlling contract execution
(define-constant SOVEREIGN_AUTHORITY tx-sender)

;; Sequential counter for resource indexing
(define-data-var resource-index uint u0)

;; Primary storage structure for resource records
(define-map resource-ledger
  { record-id: uint }
  {
    label-text: (string-ascii 64),
    custodian-principal: principal,
    magnitude-value: uint,
    height-created: uint,
    coordinates-text: (string-ascii 32),
    annotation-text: (string-ascii 128),
    classification-array: (list 10 (string-ascii 32))
  }
)

;; Authorization matrix for resource permissions
(define-map clearance-matrix
  { record-id: uint, requester-principal: principal }
  { 
    clearance-active: bool,
    authorized-by: principal,
    authorization-height: uint
  }
)

;; Monitoring registry for principal engagement
(define-map engagement-monitor
  { monitor-principal: principal, monitored-record: uint }
  {
    monitoring-initiated: uint,
    interaction-timestamp: uint
  }
)

;; Validation helper for classification entry
(define-private (validate-classification-entry (entry-text (string-ascii 32)))
  (and 
    (> (len entry-text) u0)
    (< (len entry-text) u33)
  )
)

;; Validation helper for classification array structure
(define-private (validate-classification-array (array-input (list 10 (string-ascii 32))))
  (and
    (> (len array-input) u0)
    (<= (len array-input) u10)
    (is-eq (len (filter validate-classification-entry array-input)) (len array-input))
  )
)

;; Query helper for monitoring status verification
(define-private (check-monitoring-active (record-id uint) (monitor-principal principal))
  (is-some (map-get? engagement-monitor { monitor-principal: monitor-principal, monitored-record: record-id }))
)

;; Authorization verification helper function
(define-private (verify-clearance-status (record-id uint) (requester-principal principal))
  (match (map-get? clearance-matrix { record-id: record-id, requester-principal: requester-principal })
    clearance-entry (get clearance-active clearance-entry)
    false
  )
)

;; Principal format validation helper
(define-private (validate-principal-format (principal-input principal))
  (not (is-eq principal-input 'ST000000000000000000002AMW42H))
)

;; Custodianship verification helper
(define-private (verify-custodianship (record-id uint) (claimant-principal principal))
  (match (map-get? resource-ledger { record-id: record-id })
    ledger-entry (is-eq (get custodian-principal ledger-entry) claimant-principal)
    false
  )
)

;; Record existence verification helper
(define-private (verify-record-exists (record-id uint))
  (is-some (map-get? resource-ledger { record-id: record-id }))
)

;; Read-only clearance verification endpoint
(define-read-only (query-clearance-status (record-id uint) (requester-principal principal))
  (ok (verify-clearance-status record-id requester-principal))
)

;; Public endpoint for resource record creation
(define-public (create-resource-record (label-input (string-ascii 64)) (magnitude-input uint) (coordinates-input (string-ascii 32)) 
                                    (annotation-input (string-ascii 128)) (classification-input (list 10 (string-ascii 32))))
  (let
    (
      (next-record-id (+ (var-get resource-index) u1))
    )
    (asserts! (> (len label-input) u0) ERR_LABEL_MALFORMED)
    (asserts! (< (len label-input) u65) ERR_LABEL_MALFORMED)
    (asserts! (> magnitude-input u0) ERR_QUANTITY_BOUNDS)
    (asserts! (< magnitude-input u1000000000) ERR_QUANTITY_BOUNDS)
    (asserts! (> (len coordinates-input) u0) ERR_COORDINATES_REJECTED)
    (asserts! (< (len coordinates-input) u33) ERR_COORDINATES_REJECTED)
    (asserts! (> (len annotation-input) u0) ERR_LABEL_MALFORMED)
    (asserts! (< (len annotation-input) u129) ERR_LABEL_MALFORMED)
    (asserts! (validate-classification-array classification-input) ERR_LABEL_MALFORMED)

    (map-insert resource-ledger
      { record-id: next-record-id }
      {
        label-text: label-input,
        custodian-principal: tx-sender,
        magnitude-value: magnitude-input,
        height-created: block-height,
        coordinates-text: coordinates-input,
        annotation-text: annotation-input,
        classification-array: classification-input
      }
    )
    (map-insert clearance-matrix
      { record-id: next-record-id, requester-principal: tx-sender }
      { 
        clearance-active: true,
        authorized-by: tx-sender,
        authorization-height: block-height
      }
    )
    (var-set resource-index next-record-id)
    (ok next-record-id)
  )
)

;; Public endpoint for clearance assignment
(define-public (assign-clearance-rights (record-id uint) (recipient-principal principal))
  (let
    (
      (ledger-entry (unwrap! (map-get? resource-ledger { record-id: record-id }) ERR_RECORD_MISSING))
    )
    (asserts! (verify-record-exists record-id) ERR_RECORD_MISSING)
    (asserts! (verify-custodianship record-id tx-sender) ERR_UNAUTHORIZED_ACTION)
    (asserts! (not (is-eq recipient-principal tx-sender)) ERR_AUTHENTICATION_FAILURE)

    (map-set clearance-matrix
      { record-id: record-id, requester-principal: recipient-principal }
      { 
        clearance-active: true,
        authorized-by: tx-sender,
        authorization-height: block-height
      }
    )
    (ok true)
  )
)

;; Public endpoint for monitoring engagement
(define-public (engage-monitoring-system (record-id uint))
  (let
    (
      (ledger-entry (unwrap! (map-get? resource-ledger { record-id: record-id }) ERR_RECORD_MISSING))
    )
    (asserts! (verify-record-exists record-id) ERR_RECORD_MISSING)
    (asserts! (verify-clearance-status record-id tx-sender) ERR_CLEARANCE_INSUFFICIENT)
    (asserts! (not (check-monitoring-active record-id tx-sender)) ERR_MONITOR_ACTIVE)

    (map-insert engagement-monitor
      { monitor-principal: tx-sender, monitored-record: record-id }
      {
        monitoring-initiated: block-height,
        interaction-timestamp: block-height
      }
    )
    (ok true)
  )
)

;; Public endpoint for record modification
(define-public (revise-resource-record (record-id uint) (revised-label (string-ascii 64)) (revised-magnitude uint) 
                                     (revised-coordinates (string-ascii 32)) (revised-annotation (string-ascii 128)) 
                                     (revised-classification (list 10 (string-ascii 32))))
  (let
    (
      (ledger-entry (unwrap! (map-get? resource-ledger { record-id: record-id }) ERR_RECORD_MISSING))
    )
    (asserts! (verify-record-exists record-id) ERR_RECORD_MISSING)
    (asserts! (is-eq (get custodian-principal ledger-entry) tx-sender) ERR_UNAUTHORIZED_ACTION)
    (asserts! (> (len revised-label) u0) ERR_LABEL_MALFORMED)
    (asserts! (< (len revised-label) u65) ERR_LABEL_MALFORMED)
    (asserts! (> revised-magnitude u0) ERR_QUANTITY_BOUNDS)
    (asserts! (< revised-magnitude u1000000000) ERR_QUANTITY_BOUNDS)
    (asserts! (> (len revised-coordinates) u0) ERR_COORDINATES_REJECTED)
    (asserts! (< (len revised-coordinates) u33) ERR_COORDINATES_REJECTED)
    (asserts! (> (len revised-annotation) u0) ERR_LABEL_MALFORMED)
    (asserts! (< (len revised-annotation) u129) ERR_LABEL_MALFORMED)
    (asserts! (validate-classification-array revised-classification) ERR_LABEL_MALFORMED)

    (map-set resource-ledger
      { record-id: record-id }
      (merge ledger-entry { 
        label-text: revised-label, 
        magnitude-value: revised-magnitude, 
        coordinates-text: revised-coordinates, 
        annotation-text: revised-annotation, 
        classification-array: revised-classification 
      })
    )
    (ok true)
  )
)

;; Public endpoint for custodianship transfer
(define-public (transfer-custodianship (record-id uint) (successor-principal principal))
  (let
    (
      (ledger-entry (unwrap! (map-get? resource-ledger { record-id: record-id }) ERR_RECORD_MISSING))
    )
    (asserts! (verify-record-exists record-id) ERR_RECORD_MISSING)
    (asserts! (verify-custodianship record-id tx-sender) ERR_UNAUTHORIZED_ACTION)
    (asserts! (not (is-eq successor-principal tx-sender)) ERR_AUTHENTICATION_FAILURE)
    (asserts! (validate-principal-format successor-principal) ERR_PRINCIPAL_MALFORMED)

    (map-set resource-ledger
      { record-id: record-id }
      (merge ledger-entry { custodian-principal: successor-principal })
    )
    (map-set clearance-matrix
      { record-id: record-id, requester-principal: successor-principal }
      {
        clearance-active: true,
        authorized-by: tx-sender,
        authorization-height: block-height
      }
    )
    (ok true)
  )
)

;; Public endpoint for clearance revocation
(define-public (revoke-clearance-rights (record-id uint) (target-principal principal))
  (let
    (
      (ledger-entry (unwrap! (map-get? resource-ledger { record-id: record-id }) ERR_RECORD_MISSING))
      (clearance-entry (unwrap! (map-get? clearance-matrix { record-id: record-id, requester-principal: target-principal }) ERR_UNAUTHORIZED_ACTION))
    )
    (asserts! (verify-record-exists record-id) ERR_RECORD_MISSING)
    (asserts! (verify-custodianship record-id tx-sender) ERR_UNAUTHORIZED_ACTION)
    (asserts! (not (is-eq target-principal tx-sender)) ERR_AUTHENTICATION_FAILURE)

    (map-delete clearance-matrix { record-id: record-id, requester-principal: target-principal })
    (if (check-monitoring-active record-id target-principal)
      (map-delete engagement-monitor { monitor-principal: target-principal, monitored-record: record-id })
      true
    )
    (ok true)
  )
)

;; Public endpoint for integrity verification
(define-public (validate-record-integrity (record-id uint))
  (let
    (
      (ledger-entry (unwrap! (map-get? resource-ledger { record-id: record-id }) ERR_RECORD_MISSING))
      (custodian-clearance (map-get? clearance-matrix { record-id: record-id, requester-principal: (get custodian-principal ledger-entry) }))
    )
    (asserts! (verify-record-exists record-id) ERR_RECORD_MISSING)
    (asserts! (verify-custodianship record-id tx-sender) ERR_UNAUTHORIZED_ACTION)
    (asserts! (is-some custodian-clearance) ERR_CLEARANCE_INSUFFICIENT)
    (asserts! (and (> (len (get label-text ledger-entry)) u0) (< (len (get label-text ledger-entry)) u65)) ERR_LABEL_MALFORMED)
    (asserts! (and (> (get magnitude-value ledger-entry) u0) (< (get magnitude-value ledger-entry) u1000000000)) ERR_QUANTITY_BOUNDS)
    (asserts! (and (> (len (get coordinates-text ledger-entry)) u0) (< (len (get coordinates-text ledger-entry)) u33)) ERR_COORDINATES_REJECTED)
    (asserts! (and (> (len (get annotation-text ledger-entry)) u0) (< (len (get annotation-text ledger-entry)) u129)) ERR_LABEL_MALFORMED)
    (asserts! (validate-classification-array (get classification-array ledger-entry)) ERR_LABEL_MALFORMED)
    (ok true)
  )
)

;; Public endpoint for token-based verification
(define-public (verify-with-token (record-id uint) (token-value uint) (operation-label (string-ascii 32)))
  (let
    (
      (ledger-entry (unwrap! (map-get? resource-ledger { record-id: record-id }) ERR_RECORD_MISSING))
      (clearance-entry (unwrap! (map-get? clearance-matrix { record-id: record-id, requester-principal: tx-sender }) ERR_CLEARANCE_INSUFFICIENT))
      (hash-computed (+ record-id block-height (get magnitude-value ledger-entry)))
    )
    (asserts! (verify-record-exists record-id) ERR_RECORD_MISSING)
    (asserts! (verify-clearance-status record-id tx-sender) ERR_CLEARANCE_INSUFFICIENT)
    (asserts! (> (len operation-label) u0) ERR_LABEL_MALFORMED)
    (asserts! (< (len operation-label) u33) ERR_LABEL_MALFORMED)
    (asserts! (> token-value u0) ERR_AUTHENTICATION_FAILURE)
    (asserts! (is-eq (mod hash-computed u1000) (mod token-value u1000)) ERR_AUTHENTICATION_FAILURE)

    (map-set clearance-matrix
      { record-id: record-id, requester-principal: tx-sender }
      (merge clearance-entry { authorization-height: block-height })
    )
    (ok hash-computed)
  )
)

;; Public endpoint for audit trail generation
(define-public (record-audit-entry (record-id uint) (action-type (string-ascii 32)) (action-details (string-ascii 96)))
  (let
    (
      (ledger-entry (unwrap! (map-get? resource-ledger { record-id: record-id }) ERR_RECORD_MISSING))
    )
    (asserts! (verify-record-exists record-id) ERR_RECORD_MISSING)
    (asserts! (verify-clearance-status record-id tx-sender) ERR_CLEARANCE_INSUFFICIENT)
    (asserts! (> (len action-type) u0) ERR_LABEL_MALFORMED)
    (asserts! (< (len action-type) u33) ERR_LABEL_MALFORMED)
    (asserts! (> (len action-details) u0) ERR_LABEL_MALFORMED)
    (asserts! (< (len action-details) u97) ERR_LABEL_MALFORMED)

    (map-set clearance-matrix
      { record-id: record-id, requester-principal: tx-sender }
      { 
        clearance-active: true,
        authorized-by: tx-sender,
        authorization-height: block-height
      }
    )
    (ok block-height)
  )
)

;; Public endpoint for sovereign authority override
(define-public (sovereign-reassignment (record-id uint) (new-custodian principal) (rationale-text (string-ascii 64)))
  (let
    (
      (ledger-entry (unwrap! (map-get? resource-ledger { record-id: record-id }) ERR_RECORD_MISSING))
    )
    (asserts! (is-eq tx-sender SOVEREIGN_AUTHORITY) ERR_UNAUTHORIZED_ACTION)
    (asserts! (verify-record-exists record-id) ERR_RECORD_MISSING)
    (asserts! (validate-principal-format new-custodian) ERR_PRINCIPAL_MALFORMED)
    (asserts! (> (len rationale-text) u0) ERR_LABEL_MALFORMED)
    (asserts! (< (len rationale-text) u65) ERR_LABEL_MALFORMED)
    (asserts! (not (is-eq new-custodian (get custodian-principal ledger-entry))) ERR_AUTHENTICATION_FAILURE)

    (map-set resource-ledger
      { record-id: record-id }
      (merge ledger-entry { custodian-principal: new-custodian })
    )
    (map-set clearance-matrix
      { record-id: record-id, requester-principal: new-custodian }
      {
        clearance-active: true,
        authorized-by: SOVEREIGN_AUTHORITY,
        authorization-height: block-height
      }
    )
    (ok true)
  )
)

