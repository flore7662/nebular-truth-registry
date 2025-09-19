;; Nebular Truth Repository Contract
;; Distributed ledger for maintaining verifiable knowledge records
;; and managing access permissions across networked discovery systems

;; Runtime failure response codes
(define-constant INVALID-REPOSITORY-ACCESS (err u301))
(define-constant DUPLICATE-RECORD-VIOLATION (err u302))
(define-constant MALFORMED-IDENTIFIER-STRING (err u303))
(define-constant MAGNITUDE-BOUNDARY-EXCEEDED (err u304))
(define-constant INSUFFICIENT-PRIVILEGES (err u305))
(define-constant UNKNOWN-RECIPIENT-ADDRESS (err u306))
(define-constant ADMINISTRATOR-RESTRICTED-OPERATION (err u307))
(define-constant MISSING-ACCESS-AUTHORIZATION (err u308))

;; Primary system administrator designation
(define-constant REPOSITORY-ADMINISTRATOR tx-sender)

;; Sequential record identifier management
(define-data-var global-record-sequence uint u0)

;; Access control matrix for read operations
(define-map access-authorization-matrix
  { record-identifier: uint, authorized-entity: principal }
  { read-permitted: bool }
)

;; Central repository for verified knowledge records
(define-map verified-knowledge-registry
  { record-identifier: uint }
  {
    record-descriptor: (string-ascii 64),
    origin-entity: principal,
    significance-rating: uint,
    timestamp-recorded: uint,
    detailed-annotations: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Utility function for record existence verification
(define-private (record-exists-check? (record-identifier uint))
  (is-some (map-get? verified-knowledge-registry { record-identifier: record-identifier }))
)

;; Authorization validation for original record creators
(define-private (validate-original-creator? (record-identifier uint) (requesting-entity principal))
  (match (map-get? verified-knowledge-registry { record-identifier: record-identifier })
    located-record (is-eq (get origin-entity located-record) requesting-entity)
    false
  )
)

;; Text field boundary validation utility
(define-private (verify-string-boundaries (input-text (string-ascii 64)) (minimum-chars uint) (maximum-chars uint))
  (and 
    (>= (len input-text) minimum-chars)
    (<= (len input-text) maximum-chars)
  )
)

;; Retrieves current significance measurement
(define-private (extract-significance-value (record-identifier uint))
  (default-to u0 
    (get significance-rating 
      (map-get? verified-knowledge-registry { record-identifier: record-identifier })
    )
  )
)

;; Classification tag format validator
(define-private (tag-format-compliant? (classification-tag (string-ascii 32)))
  (and 
    (> (len classification-tag) u0)
    (< (len classification-tag) u33)
  )
)

;; Comprehensive tag list validation
(define-private (verify-complete-tag-set? (tag-collection (list 10 (string-ascii 32))))
  (and
    (> (len tag-collection) u0)
    (<= (len tag-collection) u10)
    (is-eq (len (filter tag-format-compliant? tag-collection)) (len tag-collection))
  )
)

;; Counter increment with previous value retrieval
(define-private (advance-sequence-counter)
  (let ((current-sequence (var-get global-record-sequence)))
    (var-set global-record-sequence (+ current-sequence u1))
    (ok current-sequence)
  )
)

;; Primary record registration interface
(define-public (register-knowledge-discovery (record-descriptor (string-ascii 64)) (significance-rating uint) (detailed-annotations (string-ascii 128)) (classification-tags (list 10 (string-ascii 32))))
  (let
    (
      (assigned-record-id (+ (var-get global-record-sequence) u1))
    )
    ;; Input parameter validation sequence
    (asserts! (and (> (len record-descriptor) u0) (< (len record-descriptor) u65)) MALFORMED-IDENTIFIER-STRING)
    (asserts! (and (> significance-rating u0) (< significance-rating u1000000000)) MAGNITUDE-BOUNDARY-EXCEEDED)
    (asserts! (and (> (len detailed-annotations) u0) (< (len detailed-annotations) u129)) MALFORMED-IDENTIFIER-STRING)
    (asserts! (verify-complete-tag-set? classification-tags) MALFORMED-IDENTIFIER-STRING)

    ;; Insert new record into primary registry
    (map-insert verified-knowledge-registry
      { record-identifier: assigned-record-id }
      {
        record-descriptor: record-descriptor,
        origin-entity: tx-sender,
        significance-rating: significance-rating,
        timestamp-recorded: block-height,
        detailed-annotations: detailed-annotations,
        classification-tags: classification-tags
      }
    )

    ;; Establish access rights for record creator
    (map-insert access-authorization-matrix
      { record-identifier: assigned-record-id, authorized-entity: tx-sender }
      { read-permitted: true }
    )

    ;; Update global sequence tracking
    (var-set global-record-sequence assigned-record-id)
    (ok assigned-record-id)
  )
)

;; Annotation retrieval for authorized entities
(define-public (retrieve-detailed-annotations (record-identifier uint))
  (let
    (
      (located-record (unwrap! (map-get? verified-knowledge-registry { record-identifier: record-identifier }) INVALID-REPOSITORY-ACCESS))
    )
    (ok (get detailed-annotations located-record))
  )
)

;; Access privilege verification interface
(define-public (validate-entity-privileges (record-identifier uint) (requesting-entity principal))
  (let
    (
      (privilege-status (map-get? access-authorization-matrix { record-identifier: record-identifier, authorized-entity: requesting-entity }))
    )
    (ok (is-some privilege-status))
  )
)

;; Classification tag enumeration utility
(define-public (enumerate-classification-tags (record-identifier uint))
  (let
    (
      (located-record (unwrap! (map-get? verified-knowledge-registry { record-identifier: record-identifier }) INVALID-REPOSITORY-ACCESS))
    )
    (ok (len (get classification-tags located-record)))
  )
)

;; Record descriptor format compliance checker
(define-public (validate-descriptor-format (record-descriptor (string-ascii 64)))
  (ok (and (> (len record-descriptor) u0) (<= (len record-descriptor) u64)))
)

;; Ownership transfer mechanism for knowledge records
(define-public (reassign-record-ownership (record-identifier uint) (destination-entity principal))
  (let
    (
      (located-record (unwrap! (map-get? verified-knowledge-registry { record-identifier: record-identifier }) INVALID-REPOSITORY-ACCESS))
    )
    (asserts! (record-exists-check? record-identifier) INVALID-REPOSITORY-ACCESS)
    (asserts! (is-eq (get origin-entity located-record) tx-sender) INSUFFICIENT-PRIVILEGES)

    ;; Execute ownership modification
    (map-set verified-knowledge-registry
      { record-identifier: record-identifier }
      (merge located-record { origin-entity: destination-entity })
    )
    (ok true)
  )
)

;; Comprehensive record metadata modification interface
(define-public (modify-record-metadata (record-identifier uint) (updated-descriptor (string-ascii 64)) (updated-significance uint) (updated-annotations (string-ascii 128)) (updated-tags (list 10 (string-ascii 32))))
  (let
    (
      (located-record (unwrap! (map-get? verified-knowledge-registry { record-identifier: record-identifier }) INVALID-REPOSITORY-ACCESS))
    )
    ;; Permission and input validation
    (asserts! (record-exists-check? record-identifier) INVALID-REPOSITORY-ACCESS)
    (asserts! (is-eq (get origin-entity located-record) tx-sender) INSUFFICIENT-PRIVILEGES)
    (asserts! (and (> (len updated-descriptor) u0) (< (len updated-descriptor) u65)) MALFORMED-IDENTIFIER-STRING)
    (asserts! (and (> updated-significance u0) (< updated-significance u1000000000)) MAGNITUDE-BOUNDARY-EXCEEDED)
    (asserts! (and (> (len updated-annotations) u0) (< (len updated-annotations) u129)) MALFORMED-IDENTIFIER-STRING)
    (asserts! (verify-complete-tag-set? updated-tags) MALFORMED-IDENTIFIER-STRING)

    ;; Execute comprehensive metadata updates
    (map-set verified-knowledge-registry
      { record-identifier: record-identifier }
      (merge located-record { 
        record-descriptor: updated-descriptor, 
        significance-rating: updated-significance, 
        detailed-annotations: updated-annotations, 
        classification-tags: updated-tags 
      })
    )
    (ok true)
  )
)

;; Permanent record removal from repository
(define-public (purge-knowledge-record (record-identifier uint))
  (let
    (
      (located-record (unwrap! (map-get? verified-knowledge-registry { record-identifier: record-identifier }) INVALID-REPOSITORY-ACCESS))
    )
    (asserts! (record-exists-check? record-identifier) INVALID-REPOSITORY-ACCESS)
    (asserts! (is-eq (get origin-entity located-record) tx-sender) INSUFFICIENT-PRIVILEGES)

    ;; Execute permanent record deletion
    (map-delete verified-knowledge-registry { record-identifier: record-identifier })
    (ok true)
  )
)

