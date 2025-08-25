;; Velocity Wellness Information System

(define-constant protocol-master tx-sender)

;; Core system failure response identifiers
(define-constant ERR_OVERSIZED_PAYLOAD (err u304))
(define-constant ERR_INVALID_AUTHENTICATION (err u305)) 
(define-constant ERR_UNKNOWN_HEALTHCARE_ENTITY (err u306))
(define-constant ERR_MALFORMED_REFERENCE (err u303))
(define-constant ERR_INVALID_CLASSIFICATION (err u307))
(define-constant ERR_UNAUTHORIZED_ACCESS (err u308))
(define-constant ERR_REQUIRES_ADMIN_PRIVILEGES (err u300))
(define-constant ERR_RECORD_NOT_FOUND (err u301))
(define-constant ERR_DUPLICATE_RECORD_EXISTS (err u302))

;; Global system tracking variable for archive entries
(define-data-var archive-entry-sequence uint u0)

;; Primary storage for medical archive entries
(define-map medical-archive-vault
  { entry-id: uint }
  {
    patient-reference: (string-ascii 64),
    healthcare-entity: principal,
    content-size: uint,
    creation-block: uint,
    medical-notes: (string-ascii 128),
    tag-collection: (list 10 (string-ascii 32))
  }
)

;; Access control matrix for archive entries
(define-map access-control-registry
  { entry-id: uint, accessor-principal: principal }
  { access-granted: bool }
)

;; Utility function to validate individual classification tags
(define-private (check-tag-validity (individual-tag (string-ascii 32)))
  (and 
    (> (len individual-tag) u0)
    (< (len individual-tag) u33)
  )
)

;; Comprehensive validation for tag collections
(define-private (validate-tag-set (tag-set (list 10 (string-ascii 32))))
  (and
    (> (len tag-set) u0)
    (<= (len tag-set) u10)
    (is-eq (len (filter check-tag-validity tag-set)) (len tag-set))
  )
)

;; Verification of archive entry existence
(define-private (entry-exists-in-vault? (entry-id uint))
  (is-some (map-get? medical-archive-vault { entry-id: entry-id }))
)

;; Validation of healthcare entity ownership rights
(define-private (verify-entity-ownership? (entry-id uint) (entity-principal principal))
  (match (map-get? medical-archive-vault { entry-id: entry-id })
    entry-data (is-eq (get healthcare-entity entry-data) entity-principal)
    false
  )
)

;; Content size retrieval utility
(define-private (get-entry-content-size (entry-id uint))
  (default-to u0
    (get content-size
      (map-get? medical-archive-vault { entry-id: entry-id })
    )
  )
)

;; Core function for registering new medical archive entries
(define-public (create-medical-archive-entry 
  (patient-reference (string-ascii 64))
  (content-size uint)
  (medical-notes (string-ascii 128))
  (tag-collection (list 10 (string-ascii 32)))
)
  (let
    (
      (entry-id (+ (var-get archive-entry-sequence) u1))
    )
    (asserts! (> (len patient-reference) u0) ERR_MALFORMED_REFERENCE)
    (asserts! (< (len patient-reference) u65) ERR_MALFORMED_REFERENCE)
    (asserts! (> content-size u0) ERR_OVERSIZED_PAYLOAD)
    (asserts! (< content-size u1000000000) ERR_OVERSIZED_PAYLOAD)
    (asserts! (> (len medical-notes) u0) ERR_MALFORMED_REFERENCE)
    (asserts! (< (len medical-notes) u129) ERR_MALFORMED_REFERENCE)
    (asserts! (validate-tag-set tag-collection) ERR_INVALID_CLASSIFICATION)

    (map-insert medical-archive-vault
      { entry-id: entry-id }
      {
        patient-reference: patient-reference,
        healthcare-entity: tx-sender,
        content-size: content-size,
        creation-block: block-height,
        medical-notes: medical-notes,
        tag-collection: tag-collection
      }
    )

    (map-insert access-control-registry
      { entry-id: entry-id, accessor-principal: tx-sender }
      { access-granted: true }
    )

    (var-set archive-entry-sequence entry-id)
    (ok entry-id)
  )
)

;; Function to transfer healthcare entity ownership
(define-public (transfer-entity-ownership (entry-id uint) (target-entity principal))
  (let
    (
      (entry-data (unwrap! (map-get? medical-archive-vault { entry-id: entry-id }) ERR_RECORD_NOT_FOUND))
    )
    (asserts! (entry-exists-in-vault? entry-id) ERR_RECORD_NOT_FOUND)
    (asserts! (is-eq (get healthcare-entity entry-data) tx-sender) ERR_INVALID_AUTHENTICATION)

    (map-set medical-archive-vault
      { entry-id: entry-id }
      (merge entry-data { healthcare-entity: target-entity })
    )
    (ok true)
  )
)

;; Retrieval function for classification tags
(define-public (fetch-entry-tags (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? medical-archive-vault { entry-id: entry-id }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get tag-collection entry-data))
  )
)

;; Healthcare entity information lookup
(define-public (lookup-healthcare-entity (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? medical-archive-vault { entry-id: entry-id }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get healthcare-entity entry-data))
  )
)

;; Creation timestamp retrieval
(define-public (get-creation-timestamp (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? medical-archive-vault { entry-id: entry-id }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get creation-block entry-data))
  )
)

;; System-wide entry count query
(define-public (get-total-archive_count)
  (ok (var-get archive-entry-sequence))
)

;; Content size lookup by entry identifier
(define-public (fetch-content-size (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? medical-archive-vault { entry-id: entry-id }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get content-size entry-data))
  )
)

;; Medical notes retrieval function
(define-public (retrieve-medical-notes (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? medical-archive-vault { entry-id: entry-id }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get medical-notes entry-data))
  )
)

;; Access privilege verification system
(define-public (check-access-privileges (entry-id uint) (accessor-principal principal))
  (let
    (
      (access-data (unwrap! (map-get? access-control-registry { entry-id: entry-id, accessor-principal: accessor-principal }) ERR_UNAUTHORIZED_ACCESS))
    )
    (ok (get access-granted access-data))
  )
)

;; Comprehensive metadata update functionality
(define-public (modify-archive-metadata 
  (entry-id uint)
  (updated-patient-reference (string-ascii 64))
  (updated-content-size uint)
  (updated-medical-notes (string-ascii 128))
  (updated-tag-collection (list 10 (string-ascii 32)))
)
  (let
    (
      (entry-data (unwrap! (map-get? medical-archive-vault { entry-id: entry-id }) ERR_RECORD_NOT_FOUND))
    )
    (asserts! (entry-exists-in-vault? entry-id) ERR_RECORD_NOT_FOUND)
    (asserts! (is-eq (get healthcare-entity entry-data) tx-sender) ERR_INVALID_AUTHENTICATION)
    (asserts! (> (len updated-patient-reference) u0) ERR_MALFORMED_REFERENCE)
    (asserts! (< (len updated-patient-reference) u65) ERR_MALFORMED_REFERENCE)
    (asserts! (> updated-content-size u0) ERR_OVERSIZED_PAYLOAD)
    (asserts! (< updated-content-size u1000000000) ERR_OVERSIZED_PAYLOAD)
    (asserts! (> (len updated-medical-notes) u0) ERR_MALFORMED_REFERENCE)
    (asserts! (< (len updated-medical-notes) u129) ERR_MALFORMED_REFERENCE)
    (asserts! (validate-tag-set updated-tag-collection) ERR_INVALID_CLASSIFICATION)

    (map-set medical-archive-vault
      { entry-id: entry-id }
      (merge entry-data { 
        patient-reference: updated-patient-reference, 
        content-size: updated-content-size, 
        medical-notes: updated-medical-notes, 
        tag-collection: updated-tag-collection 
      })
    )
    (ok true)
  )
)

