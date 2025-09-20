;; venom-archive-protocol
;; Supports multidimensional asset classification and granular access control mechanisms

;; -----------------------------
;; ERROR CODE DEFINITIONS
;; -----------------------------
(define-constant ERR-ARTIFACT-NOT-FOUND (err u301))
(define-constant ERR-UNAUTHORIZED-ACCESS (err u307))
(define-constant ERR-DUPLICATE-REGISTRATION (err u302))
(define-constant ERR-INVALID-IDENTIFIER (err u303))
(define-constant ERR-DIMENSION-OUT-OF-BOUNDS (err u304))
(define-constant ERR-PERMISSION-DENIED (err u305))
(define-constant ERR-INVALID-RECIPIENT (err u306))
(define-constant ERR-VIEW-ACCESS-DENIED (err u308))

;; System governance principal
(define-constant PROTOCOL-OWNER tx-sender)

;; -----------------------------
;; STATE VARIABLES AND STORAGE
;; -----------------------------
;; Global counter for tracking total registered artifacts
(define-data-var total-artifacts-registered uint u0)

;; Core artifact storage mapping
(define-map artifact-vault
  { artifact-key: uint }
  {
    designation: (string-ascii 64),
    creator: principal,
    measurement-value: uint,
    creation-block: uint,
    metadata: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Access control matrix for artifact permissions
(define-map access-control-matrix
  { artifact-key: uint, user-principal: principal }
  { view-granted: bool }
)

;; -----------------------------
;; PRIVATE HELPER FUNCTIONS
;; -----------------------------
;; Verification function for artifact existence
(define-private (artifact-is-registered? (artifact-key uint))
  (is-some (map-get? artifact-vault { artifact-key: artifact-key }))
)

;; Creator verification for specific artifact
(define-private (is-creator-of-artifact? (artifact-key uint) (user principal))
  (match (map-get? artifact-vault { artifact-key: artifact-key })
    artifact-data (is-eq (get creator artifact-data) user)
    false
  )
)

;; Dimension value extraction utility
(define-private (extract-measurement-value (artifact-key uint))
  (default-to u0 
    (get measurement-value 
      (map-get? artifact-vault { artifact-key: artifact-key })
    )
  )
)

;; Tag format validation helper
(define-private (validate-classification-tag? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Comprehensive tag collection validator
(define-private (validate-all-tags? (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter validate-classification-tag? tags)) (len tags))
  )
)

;; Generic string boundary checker
(define-private (check-string-boundaries (text (string-ascii 64)) (lower-bound uint) (upper-bound uint))
  (and 
    (>= (len text) lower-bound)
    (<= (len text) upper-bound)
  )
)

;; Counter increment with previous value return
(define-private (advance-artifact-counter)
  (let ((previous-count (var-get total-artifacts-registered)))
    (var-set total-artifacts-registered (+ previous-count u1))
    (ok previous-count)
  )
)

;; -----------------------------
;; PUBLIC INTERFACE METHODS
;; -----------------------------
;; Primary artifact registration endpoint
(define-public (register-new-artifact (designation (string-ascii 64)) (measurement-value uint) (metadata (string-ascii 128)) (classification-tags (list 10 (string-ascii 32))))
  (let
    (
      (next-artifact-id (+ (var-get total-artifacts-registered) u1))
    )
    ;; Comprehensive input validation sequence
    (asserts! (and (> (len designation) u0) (< (len designation) u65)) ERR-INVALID-IDENTIFIER)
    (asserts! (and (> measurement-value u0) (< measurement-value u1000000000)) ERR-DIMENSION-OUT-OF-BOUNDS)
    (asserts! (and (> (len metadata) u0) (< (len metadata) u129)) ERR-INVALID-IDENTIFIER)
    (asserts! (validate-all-tags? classification-tags) ERR-INVALID-IDENTIFIER)

    ;; Store new artifact in vault
    (map-insert artifact-vault
      { artifact-key: next-artifact-id }
      {
        designation: designation,
        creator: tx-sender,
        measurement-value: measurement-value,
        creation-block: block-height,
        metadata: metadata,
        classification-tags: classification-tags
      }
    )

    ;; Grant initial view access to creator
    (map-insert access-control-matrix
      { artifact-key: next-artifact-id, user-principal: tx-sender }
      { view-granted: true }
    )

    ;; Update global counter
    (var-set total-artifacts-registered next-artifact-id)
    (ok next-artifact-id)
  )
)

;; Metadata retrieval interface
(define-public (retrieve-artifact-metadata (artifact-key uint))
  (let
    (
      (artifact-data (unwrap! (map-get? artifact-vault { artifact-key: artifact-key }) ERR-ARTIFACT-NOT-FOUND))
    )
    (ok (get metadata artifact-data))
  )
)

;; Access permission verification endpoint
(define-public (check-user-access (artifact-key uint) (user-principal principal))
  (let
    (
      (access-record (map-get? access-control-matrix { artifact-key: artifact-key, user-principal: user-principal }))
    )
    (ok (is-some access-record))
  )
)

;; Classification tag counter
(define-public (get-tag-count (artifact-key uint))
  (let
    (
      (artifact-data (unwrap! (map-get? artifact-vault { artifact-key: artifact-key }) ERR-ARTIFACT-NOT-FOUND))
    )
    (ok (len (get classification-tags artifact-data)))
  )
)

;; Designation format validator
(define-public (verify-designation-format (designation (string-ascii 64)))
  (ok (and (> (len designation) u0) (<= (len designation) u64)))
)

;; Ownership transfer mechanism
(define-public (transfer-artifact-ownership (artifact-key uint) (new-creator principal))
  (let
    (
      (current-artifact (unwrap! (map-get? artifact-vault { artifact-key: artifact-key }) ERR-ARTIFACT-NOT-FOUND))
    )
    (asserts! (artifact-is-registered? artifact-key) ERR-ARTIFACT-NOT-FOUND)
    (asserts! (is-eq (get creator current-artifact) tx-sender) ERR-PERMISSION-DENIED)

    ;; Execute ownership transfer
    (map-set artifact-vault
      { artifact-key: artifact-key }
      (merge current-artifact { creator: new-creator })
    )
    (ok true)
  )
)

;; Comprehensive artifact modification interface
(define-public (update-artifact-properties (artifact-key uint) (updated-designation (string-ascii 64)) (updated-measurement uint) (updated-metadata (string-ascii 128)) (updated-tags (list 10 (string-ascii 32))))
  (let
    (
      (existing-artifact (unwrap! (map-get? artifact-vault { artifact-key: artifact-key }) ERR-ARTIFACT-NOT-FOUND))
    )
    ;; Multi-stage validation protocol
    (asserts! (artifact-is-registered? artifact-key) ERR-ARTIFACT-NOT-FOUND)
    (asserts! (is-eq (get creator existing-artifact) tx-sender) ERR-PERMISSION-DENIED)
    (asserts! (and (> (len updated-designation) u0) (< (len updated-designation) u65)) ERR-INVALID-IDENTIFIER)
    (asserts! (and (> updated-measurement u0) (< updated-measurement u1000000000)) ERR-DIMENSION-OUT-OF-BOUNDS)
    (asserts! (and (> (len updated-metadata) u0) (< (len updated-metadata) u129)) ERR-INVALID-IDENTIFIER)
    (asserts! (validate-all-tags? updated-tags) ERR-INVALID-IDENTIFIER)

    ;; Apply comprehensive updates
    (map-set artifact-vault
      { artifact-key: artifact-key }
      (merge existing-artifact { 
        designation: updated-designation, 
        measurement-value: updated-measurement, 
        metadata: updated-metadata, 
        classification-tags: updated-tags 
      })
    )
    (ok true)
  )
)

;; Artifact deletion mechanism
(define-public (delete-artifact (artifact-key uint))
  (let
    (
      (target-artifact (unwrap! (map-get? artifact-vault { artifact-key: artifact-key }) ERR-ARTIFACT-NOT-FOUND))
    )
    (asserts! (artifact-is-registered? artifact-key) ERR-ARTIFACT-NOT-FOUND)
    (asserts! (is-eq (get creator target-artifact) tx-sender) ERR-PERMISSION-DENIED)

    ;; Execute artifact removal
    (map-delete artifact-vault { artifact-key: artifact-key })
    (ok true)
  )
)

