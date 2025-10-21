;; Cexthereal-Catalog-Engine
;; ========================================
;; PROTOCOL ADMINISTRATOR CONFIGURATION
;; ========================================
(define-constant PROTOCOL_OWNER tx-sender)


;; ========================================
;; PRIMARY ENTITY STORAGE MAP
;; ========================================
(define-map cosmic-entities
  { entity-id: uint }
  {
    entity-label: (string-ascii 64),
    custodian-address: principal,
    mass-measurement: uint,
    registration-height: uint,
    spatial-coordinates: (string-ascii 32),
    metadata-description: (string-ascii 128),
    classification-markers: (list 10 (string-ascii 32))
  }
)

;; ========================================
;; CUSTODIAN MONITORING MAP
;; ========================================
(define-map custodian-watchlist
  { watcher-address: principal, monitored-entity: uint }
  {
    tracking-initiated: uint,
    tracking-updated: uint
  }
)

;; ========================================
;; PERMISSION CONTROL MAP
;; ========================================
(define-map permission-registry
  { entity-id: uint, requester-address: principal }
  { 
    permission-status: bool,
    authorized-by: principal,
    permission-height: uint
  }
)
;; ========================================
;; SYSTEM RESPONSE CODES
;; ========================================
(define-constant ERR_RECORD_MISSING (err u301))
(define-constant ERR_DUPLICATE_ENTRY (err u302))
(define-constant ERR_LABEL_VALIDATION (err u303))
(define-constant ERR_MEASUREMENT_RANGE (err u304))
(define-constant ERR_UNAUTHORIZED_ACTION (err u305))
(define-constant ERR_LOCATION_INVALID (err u306))
(define-constant ERR_ACTION_RESTRICTED (err u307))
(define-constant ERR_NO_PERMISSION (err u308))
(define-constant ERR_VERIFICATION_FAILURE (err u309))
(define-constant ERR_PRINCIPAL_MALFORMED (err u310))
(define-constant ERR_DUPLICATE_TRACKING (err u311))
(define-constant ERR_NOT_MONITORING (err u312))

;; ========================================
;; PROTOCOL STATE VARIABLES
;; ========================================
(define-data-var registry-index uint u0)

;; ========================================
;; INTERNAL VALIDATION FUNCTIONS
;; ========================================

(define-private (entity-exists? (record-id uint))
  (is-some (map-get? cosmic-entities { entity-id: record-id }))
)

(define-private (is-custodian? (record-id uint) (requester principal))
  (match (map-get? cosmic-entities { entity-id: record-id })
    entity-data (is-eq (get custodian-address entity-data) requester)
    false
  )
)

(define-private (valid-principal? (target principal))
  (not (is-eq target 'ST000000000000000000002AMW42H))
)

(define-private (has-permission? (record-id uint) (requester principal))
  (match (map-get? permission-registry { entity-id: record-id, requester-address: requester })
    permission-data (get permission-status permission-data)
    false
  )
)

(define-private (is-monitored? (record-id uint) (watcher principal))
  (is-some (map-get? custodian-watchlist { watcher-address: watcher, monitored-entity: record-id }))
)

;; ========================================
;; CLASSIFICATION MARKER VALIDATION
;; ========================================

(define-private (validate-marker (marker (string-ascii 32)))
  (and 
    (> (len marker) u0)
    (< (len marker) u33)
  )
)

(define-private (validate-marker-list (markers (list 10 (string-ascii 32))))
  (and
    (> (len markers) u0)
    (<= (len markers) u10)
    (is-eq (len (filter validate-marker markers)) (len markers))
  )
)

;; ========================================
;; PUBLIC READ-ONLY QUERY FUNCTION
;; ========================================

(define-read-only (query-permission-state (record-id uint) (requester principal))
  (ok (has-permission? record-id requester))
)

;; ========================================
;; ENTITY REGISTRATION ENDPOINT
;; ========================================

(define-public (register-cosmic-entity (label (string-ascii 64)) (measurement uint) (coordinates (string-ascii 32)) 
                                       (description (string-ascii 128)) (markers (list 10 (string-ascii 32))))
  (let
    (
      (new-entity-id (+ (var-get registry-index) u1))
    )
    (asserts! (> (len label) u0) ERR_LABEL_VALIDATION)
    (asserts! (< (len label) u65) ERR_LABEL_VALIDATION)
    (asserts! (> measurement u0) ERR_MEASUREMENT_RANGE)
    (asserts! (< measurement u1000000000) ERR_MEASUREMENT_RANGE)
    (asserts! (> (len coordinates) u0) ERR_LOCATION_INVALID)
    (asserts! (< (len coordinates) u33) ERR_LOCATION_INVALID)
    (asserts! (> (len description) u0) ERR_LABEL_VALIDATION)
    (asserts! (< (len description) u129) ERR_LABEL_VALIDATION)
    (asserts! (validate-marker-list markers) ERR_LABEL_VALIDATION)

    (map-insert cosmic-entities
      { entity-id: new-entity-id }
      {
        entity-label: label,
        custodian-address: tx-sender,
        mass-measurement: measurement,
        registration-height: block-height,
        spatial-coordinates: coordinates,
        metadata-description: description,
        classification-markers: markers
      }
    )
    (map-insert permission-registry
      { entity-id: new-entity-id, requester-address: tx-sender }
      { 
        permission-status: true,
        authorized-by: tx-sender,
        permission-height: block-height
      }
    )
    (var-set registry-index new-entity-id)
    (ok new-entity-id)
  )
)

;; ========================================
;; ENTITY DATA MODIFICATION ENDPOINT
;; ========================================

(define-public (update-entity-metadata (record-id uint) (new-label (string-ascii 64)) (new-measurement uint) 
                                       (new-coordinates (string-ascii 32)) (new-description (string-ascii 128)) 
                                       (new-markers (list 10 (string-ascii 32))))
  (let
    (
      (entity-data (unwrap! (map-get? cosmic-entities { entity-id: record-id }) ERR_RECORD_MISSING))
    )
    (asserts! (entity-exists? record-id) ERR_RECORD_MISSING)
    (asserts! (is-eq (get custodian-address entity-data) tx-sender) ERR_UNAUTHORIZED_ACTION)
    (asserts! (> (len new-label) u0) ERR_LABEL_VALIDATION)
    (asserts! (< (len new-label) u65) ERR_LABEL_VALIDATION)
    (asserts! (> new-measurement u0) ERR_MEASUREMENT_RANGE)
    (asserts! (< new-measurement u1000000000) ERR_MEASUREMENT_RANGE)
    (asserts! (> (len new-coordinates) u0) ERR_LOCATION_INVALID)
    (asserts! (< (len new-coordinates) u33) ERR_LOCATION_INVALID)
    (asserts! (> (len new-description) u0) ERR_LABEL_VALIDATION)
    (asserts! (< (len new-description) u129) ERR_LABEL_VALIDATION)
    (asserts! (validate-marker-list new-markers) ERR_LABEL_VALIDATION)

    (map-set cosmic-entities
      { entity-id: record-id }
      (merge entity-data { 
        entity-label: new-label, 
        mass-measurement: new-measurement, 
        spatial-coordinates: new-coordinates, 
        metadata-description: new-description, 
        classification-markers: new-markers 
      })
    )
    (ok true)
  )
)

;; ========================================
;; CUSTODIAN TRANSFER ENDPOINT
;; ========================================

(define-public (transfer-custodianship (record-id uint) (new-custodian principal))
  (let
    (
      (entity-data (unwrap! (map-get? cosmic-entities { entity-id: record-id }) ERR_RECORD_MISSING))
    )
    (asserts! (entity-exists? record-id) ERR_RECORD_MISSING)
    (asserts! (is-custodian? record-id tx-sender) ERR_UNAUTHORIZED_ACTION)
    (asserts! (not (is-eq new-custodian tx-sender)) ERR_VERIFICATION_FAILURE)
    (asserts! (valid-principal? new-custodian) ERR_PRINCIPAL_MALFORMED)

    (map-set cosmic-entities
      { entity-id: record-id }
      (merge entity-data { custodian-address: new-custodian })
    )
    (map-set permission-registry
      { entity-id: record-id, requester-address: new-custodian }
      {
        permission-status: true,
        authorized-by: tx-sender,
        permission-height: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; PERMISSION GRANT ENDPOINT
;; ========================================

(define-public (grant-access-permission (record-id uint) (recipient principal))
  (let
    (
      (entity-data (unwrap! (map-get? cosmic-entities { entity-id: record-id }) ERR_RECORD_MISSING))
    )
    (asserts! (entity-exists? record-id) ERR_RECORD_MISSING)
    (asserts! (is-custodian? record-id tx-sender) ERR_UNAUTHORIZED_ACTION)
    (asserts! (not (is-eq recipient tx-sender)) ERR_VERIFICATION_FAILURE)

    (map-set permission-registry
      { entity-id: record-id, requester-address: recipient }
      { 
        permission-status: true,
        authorized-by: tx-sender,
        permission-height: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; PERMISSION REVOCATION ENDPOINT
;; ========================================

(define-public (revoke-access-permission (record-id uint) (target principal))
  (let
    (
      (entity-data (unwrap! (map-get? cosmic-entities { entity-id: record-id }) ERR_RECORD_MISSING))
      (permission-data (unwrap! (map-get? permission-registry { entity-id: record-id, requester-address: target }) ERR_UNAUTHORIZED_ACTION))
    )
    (asserts! (entity-exists? record-id) ERR_RECORD_MISSING)
    (asserts! (is-custodian? record-id tx-sender) ERR_UNAUTHORIZED_ACTION)
    (asserts! (not (is-eq target tx-sender)) ERR_VERIFICATION_FAILURE)

    (map-delete permission-registry { entity-id: record-id, requester-address: target })
    (if (is-monitored? record-id target)
      (map-delete custodian-watchlist { watcher-address: target, monitored-entity: record-id })
      true
    )
    (ok true)
  )
)

;; ========================================
;; WATCHLIST ADDITION ENDPOINT
;; ========================================

(define-public (add-to-monitoring-list (record-id uint))
  (let
    (
      (entity-data (unwrap! (map-get? cosmic-entities { entity-id: record-id }) ERR_RECORD_MISSING))
    )
    (asserts! (entity-exists? record-id) ERR_RECORD_MISSING)
    (asserts! (has-permission? record-id tx-sender) ERR_NO_PERMISSION)
    (asserts! (not (is-monitored? record-id tx-sender)) ERR_DUPLICATE_TRACKING)

    (map-insert custodian-watchlist
      { watcher-address: tx-sender, monitored-entity: record-id }
      {
        tracking-initiated: block-height,
        tracking-updated: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; ENTITY INTEGRITY VERIFICATION ENDPOINT
;; ========================================

(define-public (validate-entity-integrity (record-id uint))
  (let
    (
      (entity-data (unwrap! (map-get? cosmic-entities { entity-id: record-id }) ERR_RECORD_MISSING))
      (custodian-permission (map-get? permission-registry { entity-id: record-id, requester-address: (get custodian-address entity-data) }))
    )
    (asserts! (entity-exists? record-id) ERR_RECORD_MISSING)
    (asserts! (is-custodian? record-id tx-sender) ERR_UNAUTHORIZED_ACTION)
    (asserts! (is-some custodian-permission) ERR_NO_PERMISSION)
    (asserts! (and (> (len (get entity-label entity-data)) u0) (< (len (get entity-label entity-data)) u65)) ERR_LABEL_VALIDATION)
    (asserts! (and (> (get mass-measurement entity-data) u0) (< (get mass-measurement entity-data) u1000000000)) ERR_MEASUREMENT_RANGE)
    (asserts! (and (> (len (get spatial-coordinates entity-data)) u0) (< (len (get spatial-coordinates entity-data)) u33)) ERR_LOCATION_INVALID)
    (asserts! (and (> (len (get metadata-description entity-data)) u0) (< (len (get metadata-description entity-data)) u129)) ERR_LABEL_VALIDATION)
    (asserts! (validate-marker-list (get classification-markers entity-data)) ERR_LABEL_VALIDATION)
    (ok true)
  )
)

;; ========================================
;; CRYPTOGRAPHIC AUTHENTICATION ENDPOINT
;; ========================================

(define-public (execute-authentication-protocol (record-id uint) (challenge-code uint) (action-label (string-ascii 32)))
  (let
    (
      (entity-data (unwrap! (map-get? cosmic-entities { entity-id: record-id }) ERR_RECORD_MISSING))
      (permission-data (unwrap! (map-get? permission-registry { entity-id: record-id, requester-address: tx-sender }) ERR_NO_PERMISSION))
      (computed-hash (+ record-id block-height (get mass-measurement entity-data)))
    )
    (asserts! (entity-exists? record-id) ERR_RECORD_MISSING)
    (asserts! (has-permission? record-id tx-sender) ERR_NO_PERMISSION)
    (asserts! (> (len action-label) u0) ERR_LABEL_VALIDATION)
    (asserts! (< (len action-label) u33) ERR_LABEL_VALIDATION)
    (asserts! (> challenge-code u0) ERR_VERIFICATION_FAILURE)
    (asserts! (is-eq (mod computed-hash u1000) (mod challenge-code u1000)) ERR_VERIFICATION_FAILURE)

    (map-set permission-registry
      { entity-id: record-id, requester-address: tx-sender }
      (merge permission-data { permission-height: block-height })
    )
    (ok computed-hash)
  )
)

;; ========================================
;; ACTIVITY LOG GENERATION ENDPOINT
;; ========================================

(define-public (create-audit-record (record-id uint) (event-category (string-ascii 32)) (event-metadata (string-ascii 96)))
  (let
    (
      (entity-data (unwrap! (map-get? cosmic-entities { entity-id: record-id }) ERR_RECORD_MISSING))
    )
    (asserts! (entity-exists? record-id) ERR_RECORD_MISSING)
    (asserts! (has-permission? record-id tx-sender) ERR_NO_PERMISSION)
    (asserts! (> (len event-category) u0) ERR_LABEL_VALIDATION)
    (asserts! (< (len event-category) u33) ERR_LABEL_VALIDATION)
    (asserts! (> (len event-metadata) u0) ERR_LABEL_VALIDATION)
    (asserts! (< (len event-metadata) u97) ERR_LABEL_VALIDATION)

    (map-set permission-registry
      { entity-id: record-id, requester-address: tx-sender }
      { 
        permission-status: true,
        authorized-by: tx-sender,
        permission-height: block-height
      }
    )
    (ok block-height)
  )
)

;; ========================================
;; ADMINISTRATIVE OVERRIDE ENDPOINT
;; ========================================

(define-public (override-custodian-assignment (record-id uint) (override-custodian principal) (override-reason (string-ascii 64)))
  (let
    (
      (entity-data (unwrap! (map-get? cosmic-entities { entity-id: record-id }) ERR_RECORD_MISSING))
    )
    (asserts! (is-eq tx-sender PROTOCOL_OWNER) ERR_UNAUTHORIZED_ACTION)
    (asserts! (entity-exists? record-id) ERR_RECORD_MISSING)
    (asserts! (valid-principal? override-custodian) ERR_PRINCIPAL_MALFORMED)
    (asserts! (> (len override-reason) u0) ERR_LABEL_VALIDATION)
    (asserts! (< (len override-reason) u65) ERR_LABEL_VALIDATION)
    (asserts! (not (is-eq override-custodian (get custodian-address entity-data))) ERR_VERIFICATION_FAILURE)

    (map-set cosmic-entities
      { entity-id: record-id }
      (merge entity-data { custodian-address: override-custodian })
    )
    (map-set permission-registry
      { entity-id: record-id, requester-address: override-custodian }
      {
        permission-status: true,
        authorized-by: PROTOCOL_OWNER,
        permission-height: block-height
      }
    )
    (ok true)
  )
)

