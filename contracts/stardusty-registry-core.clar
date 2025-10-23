;; stardusty-registry-cor

;; ========================================
;; ERROR CODES AND SYSTEM CONSTANTS
;; ========================================
(define-constant CONTRACT_DEPLOYER tx-sender)
(define-constant ERR_ARTIFACT_MISSING (err u401))
(define-constant ERR_ARTIFACT_EXISTS (err u402))
(define-constant ERR_INVALID_LABEL (err u403))
(define-constant ERR_INVALID_METRICS (err u404))
(define-constant ERR_PERMISSION_DENIED (err u405))
(define-constant ERR_INVALID_SOURCE (err u406))
(define-constant ERR_OPERATION_FORBIDDEN (err u407))
(define-constant ERR_ACCESS_BLOCKED (err u408))
(define-constant ERR_INVALID_CREDENTIAL (err u409))
(define-constant ERR_INVALID_ADDRESS (err u410))
(define-constant ERR_ALREADY_MONITORED (err u411))
(define-constant ERR_NOT_MONITORED (err u412))

;; ========================================
;; STATE VARIABLES
;; ========================================
(define-data-var artifact-sequence-number uint u0)

;; ========================================
;; CORE DATA STRUCTURES
;; ========================================

;; Artifact metadata storage
(define-map cosmic-artifacts
  { artifact-id: uint }
  {
    label-text: (string-ascii 64),
    owner-address: principal,
    mass-value: uint,
    creation-height: uint,
    source-location: (string-ascii 32),
    metadata-notes: (string-ascii 128),
    classification-list: (list 10 (string-ascii 32))
  }
)

;; Owner monitoring system
(define-map owner-monitors
  { owner-addr: principal, artifact-id: uint }
  {
    monitor-start: uint,
    monitor-update: uint
  }
)

;; Permission management
(define-map permission-grants
  { artifact-id: uint, grantee-addr: principal }
  { 
    is-authorized: bool,
    granted-by: principal,
    grant-height: uint
  }
)

;; ========================================
;; INTERNAL UTILITY FUNCTIONS
;; ========================================

;; Check if artifact exists in registry
(define-private (artifact-exists-check (artifact-id uint))
  (is-some (map-get? cosmic-artifacts { artifact-id: artifact-id }))
)

;; Validate ownership of artifact
(define-private (ownership-validator (artifact-id uint) (caller principal))
  (match (map-get? cosmic-artifacts { artifact-id: artifact-id })
    artifact-data (is-eq (get owner-address artifact-data) caller)
    false
  )
)

;; Validate single classification tag
(define-private (single-tag-validator (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Validate complete classification list
(define-private (classification-validator (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter single-tag-validator tags)) (len tags))
  )
)

;; Principal address validation
(define-private (principal-validator (addr principal))
  (not (is-eq addr 'ST000000000000000000002AMW42H))
)

;; Check permission status
(define-private (permission-checker (artifact-id uint) (addr principal))
  (match (map-get? permission-grants { artifact-id: artifact-id, grantee-addr: addr })
    grant-data (get is-authorized grant-data)
    false
  )
)

;; Check monitoring status
(define-private (monitoring-status-check (artifact-id uint) (owner principal))
  (is-some (map-get? owner-monitors { owner-addr: owner, artifact-id: artifact-id }))
)

;; Retrieve artifact mass value
(define-private (mass-retriever (artifact-id uint))
  (default-to u0 
    (get mass-value 
      (map-get? cosmic-artifacts { artifact-id: artifact-id })
    )
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - REGISTRATION
;; ========================================

;; Register new cosmic artifact
(define-public (register-new-artifact (label (string-ascii 64)) (mass uint) (source (string-ascii 32)) 
                                      (notes (string-ascii 128)) (classifications (list 10 (string-ascii 32))))
  (let
    (
      (next-artifact-id (+ (var-get artifact-sequence-number) u1))
    )
    ;; Input validation checks
    (asserts! (> (len label) u0) ERR_INVALID_LABEL)
    (asserts! (< (len label) u65) ERR_INVALID_LABEL)
    (asserts! (> mass u0) ERR_INVALID_METRICS)
    (asserts! (< mass u1000000000) ERR_INVALID_METRICS)
    (asserts! (> (len source) u0) ERR_INVALID_SOURCE)
    (asserts! (< (len source) u33) ERR_INVALID_SOURCE)
    (asserts! (> (len notes) u0) ERR_INVALID_LABEL)
    (asserts! (< (len notes) u129) ERR_INVALID_LABEL)
    (asserts! (classification-validator classifications) ERR_INVALID_LABEL)

    ;; Create artifact record
    (map-insert cosmic-artifacts
      { artifact-id: next-artifact-id }
      {
        label-text: label,
        owner-address: tx-sender,
        mass-value: mass,
        creation-height: block-height,
        source-location: source,
        metadata-notes: notes,
        classification-list: classifications
      }
    )

    ;; Grant initial permission to creator
    (map-insert permission-grants
      { artifact-id: next-artifact-id, grantee-addr: tx-sender }
      { 
        is-authorized: true,
        granted-by: tx-sender,
        grant-height: block-height
      }
    )
    (var-set artifact-sequence-number next-artifact-id)
    (ok next-artifact-id)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - UPDATES
;; ========================================

;; Update artifact metadata
(define-public (update-artifact-metadata (artifact-id uint) (new-label (string-ascii 64)) (new-mass uint) 
                                        (new-source (string-ascii 32)) (new-notes (string-ascii 128)) 
                                        (new-classifications (list 10 (string-ascii 32))))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifacts { artifact-id: artifact-id }) ERR_ARTIFACT_MISSING))
    )
    ;; Ownership and validation checks
    (asserts! (artifact-exists-check artifact-id) ERR_ARTIFACT_MISSING)
    (asserts! (is-eq (get owner-address artifact-data) tx-sender) ERR_PERMISSION_DENIED)
    (asserts! (> (len new-label) u0) ERR_INVALID_LABEL)
    (asserts! (< (len new-label) u65) ERR_INVALID_LABEL)
    (asserts! (> new-mass u0) ERR_INVALID_METRICS)
    (asserts! (< new-mass u1000000000) ERR_INVALID_METRICS)
    (asserts! (> (len new-source) u0) ERR_INVALID_SOURCE)
    (asserts! (< (len new-source) u33) ERR_INVALID_SOURCE)
    (asserts! (> (len new-notes) u0) ERR_INVALID_LABEL)
    (asserts! (< (len new-notes) u129) ERR_INVALID_LABEL)
    (asserts! (classification-validator new-classifications) ERR_INVALID_LABEL)

    ;; Apply updates to artifact
    (map-set cosmic-artifacts
      { artifact-id: artifact-id }
      (merge artifact-data { 
        label-text: new-label, 
        mass-value: new-mass, 
        source-location: new-source, 
        metadata-notes: new-notes, 
        classification-list: new-classifications 
      })
    )
    (ok true)
  )
)


;; ========================================
;; PUBLIC FUNCTIONS - INTEGRITY VALIDATION
;; ========================================

;; Validate artifact data integrity
(define-public (validate-artifact-integrity (artifact-id uint))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifacts { artifact-id: artifact-id }) ERR_ARTIFACT_MISSING))
      (owner-grant (map-get? permission-grants { artifact-id: artifact-id, grantee-addr: (get owner-address artifact-data) }))
    )
    ;; Ownership validation
    (asserts! (artifact-exists-check artifact-id) ERR_ARTIFACT_MISSING)
    (asserts! (ownership-validator artifact-id tx-sender) ERR_PERMISSION_DENIED)

    ;; Integrity checks
    (asserts! (is-some owner-grant) ERR_ACCESS_BLOCKED)
    (asserts! (and (> (len (get label-text artifact-data)) u0) (< (len (get label-text artifact-data)) u65)) ERR_INVALID_LABEL)
    (asserts! (and (> (get mass-value artifact-data) u0) (< (get mass-value artifact-data) u1000000000)) ERR_INVALID_METRICS)
    (asserts! (and (> (len (get source-location artifact-data)) u0) (< (len (get source-location artifact-data)) u33)) ERR_INVALID_SOURCE)
    (asserts! (and (> (len (get metadata-notes artifact-data)) u0) (< (len (get metadata-notes artifact-data)) u129)) ERR_INVALID_LABEL)
    (asserts! (classification-validator (get classification-list artifact-data)) ERR_INVALID_LABEL)

    (ok true)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - EMERGENCY OPERATIONS
;; ========================================

;; Emergency ownership override by contract deployer
(define-public (emergency-ownership-override (artifact-id uint) (recipient principal) (justification (string-ascii 64)))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifacts { artifact-id: artifact-id }) ERR_ARTIFACT_MISSING))
    )
    ;; Deployer authority validation
    (asserts! (is-eq tx-sender CONTRACT_DEPLOYER) ERR_PERMISSION_DENIED)
    (asserts! (artifact-exists-check artifact-id) ERR_ARTIFACT_MISSING)
    (asserts! (principal-validator recipient) ERR_INVALID_ADDRESS)
    (asserts! (> (len justification) u0) ERR_INVALID_LABEL)
    (asserts! (< (len justification) u65) ERR_INVALID_LABEL)
    (asserts! (not (is-eq recipient (get owner-address artifact-data))) ERR_INVALID_CREDENTIAL)

    ;; Execute emergency override
    (map-set cosmic-artifacts
      { artifact-id: artifact-id }
      (merge artifact-data { owner-address: recipient })
    )

    ;; Grant permissions to new owner
    (map-set permission-grants
      { artifact-id: artifact-id, grantee-addr: recipient }
      {
        is-authorized: true,
        granted-by: CONTRACT_DEPLOYER,
        grant-height: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - OWNERSHIP TRANSFER
;; ========================================

;; Transfer ownership to new principal
(define-public (transfer-artifact-ownership (artifact-id uint) (recipient principal))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifacts { artifact-id: artifact-id }) ERR_ARTIFACT_MISSING))
    )
    ;; Ownership validation
    (asserts! (artifact-exists-check artifact-id) ERR_ARTIFACT_MISSING)
    (asserts! (ownership-validator artifact-id tx-sender) ERR_PERMISSION_DENIED)
    (asserts! (not (is-eq recipient tx-sender)) ERR_INVALID_CREDENTIAL)
    (asserts! (principal-validator recipient) ERR_INVALID_ADDRESS)

    ;; Execute ownership transfer
    (map-set cosmic-artifacts
      { artifact-id: artifact-id }
      (merge artifact-data { owner-address: recipient })
    )

    ;; Grant permissions to new owner
    (map-set permission-grants
      { artifact-id: artifact-id, grantee-addr: recipient }
      {
        is-authorized: true,
        granted-by: tx-sender,
        grant-height: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - PERMISSION MANAGEMENT
;; ========================================

;; Revoke access permissions
(define-public (revoke-access-permission (artifact-id uint) (revokee principal))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifacts { artifact-id: artifact-id }) ERR_ARTIFACT_MISSING))
      (grant-data (unwrap! (map-get? permission-grants { artifact-id: artifact-id, grantee-addr: revokee }) ERR_PERMISSION_DENIED))
    )
    ;; Ownership and permission validation
    (asserts! (artifact-exists-check artifact-id) ERR_ARTIFACT_MISSING)
    (asserts! (ownership-validator artifact-id tx-sender) ERR_PERMISSION_DENIED)
    (asserts! (not (is-eq revokee tx-sender)) ERR_INVALID_CREDENTIAL)

    ;; Remove permission grant
    (map-delete permission-grants { artifact-id: artifact-id, grantee-addr: revokee })

    ;; Remove from monitoring if active
    (if (monitoring-status-check artifact-id revokee)
      (map-delete owner-monitors { owner-addr: revokee, artifact-id: artifact-id })
      true
    )
    (ok true)
  )
)

;; ========================================
;; READ-ONLY FUNCTIONS
;; ========================================

;; Check access permission status
(define-read-only (check-access-permission (artifact-id uint) (checker principal))
  (ok (permission-checker artifact-id checker))
)

;; ========================================
;; PUBLIC FUNCTIONS - SECURITY OPERATIONS
;; ========================================

;; Execute security verification protocol
(define-public (security-verification-protocol (artifact-id uint) (verification-code uint) (operation-type (string-ascii 32)))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifacts { artifact-id: artifact-id }) ERR_ARTIFACT_MISSING))
      (grant-data (unwrap! (map-get? permission-grants { artifact-id: artifact-id, grantee-addr: tx-sender }) ERR_ACCESS_BLOCKED))
      (computed-hash (+ artifact-id block-height (get mass-value artifact-data)))
    )
    ;; Security validation
    (asserts! (artifact-exists-check artifact-id) ERR_ARTIFACT_MISSING)
    (asserts! (permission-checker artifact-id tx-sender) ERR_ACCESS_BLOCKED)
    (asserts! (> (len operation-type) u0) ERR_INVALID_LABEL)
    (asserts! (< (len operation-type) u33) ERR_INVALID_LABEL)
    (asserts! (> verification-code u0) ERR_INVALID_CREDENTIAL)

    ;; Verification protocol execution
    (asserts! (is-eq (mod computed-hash u1000) (mod verification-code u1000)) ERR_INVALID_CREDENTIAL)

    ;; Update authorization timestamp
    (map-set permission-grants
      { artifact-id: artifact-id, grantee-addr: tx-sender }
      (merge grant-data { grant-height: block-height })
    )

    (ok computed-hash)
  )
)

;; Create audit log entry
(define-public (create-audit-log (artifact-id uint) (log-category (string-ascii 32)) (log-details (string-ascii 96)))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifacts { artifact-id: artifact-id }) ERR_ARTIFACT_MISSING))
    )
    ;; Permission and validation checks
    (asserts! (artifact-exists-check artifact-id) ERR_ARTIFACT_MISSING)
    (asserts! (permission-checker artifact-id tx-sender) ERR_ACCESS_BLOCKED)
    (asserts! (> (len log-category) u0) ERR_INVALID_LABEL)
    (asserts! (< (len log-category) u33) ERR_INVALID_LABEL)
    (asserts! (> (len log-details) u0) ERR_INVALID_LABEL)
    (asserts! (< (len log-details) u97) ERR_INVALID_LABEL)

    ;; Update permission record with audit timestamp
    (map-set permission-grants
      { artifact-id: artifact-id, grantee-addr: tx-sender }
      { 
        is-authorized: true,
        granted-by: tx-sender,
        grant-height: block-height
      }
    )

    (ok block-height)
  )
)


