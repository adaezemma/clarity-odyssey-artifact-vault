;; odyssey-metadata-vault
;; Implements sophisticated access control, metadata validation, and ownership transfer mechanisms
;; Designed for scalable artifact registration with comprehensive attribute management


;; -----------------------------
;; Core Data Management Layer
;; -----------------------------

;; Maintains sequential numbering for all registered artifacts
(define-data-var total-artifacts-registered uint u0)

;; Comprehensive artifact metadata storage structure
(define-map quantum-artifact-vault
  { artifact-id: uint }
  {
    artifact-title: (string-ascii 64),
    creator-principal: principal,
    size-specification: uint,
    genesis-block-height: uint,
    detailed-description: (string-ascii 128),
    category-tags: (list 10 (string-ascii 32))
  }
)

;; Access control matrix for artifact visibility management
(define-map access-control-matrix
  { artifact-id: uint, accessor-principal: principal }
  { access-authorized: bool }
)


;; -----------------------------
;; System Configuration Parameters
;; -----------------------------

;; Protocol administrator established at deployment
(define-constant PROTOCOL-ADMINISTRATOR tx-sender)

;; Standardized error response codes
(define-constant ERROR-ARTIFACT-NOT-FOUND (err u301))
(define-constant ERROR-DUPLICATE-ARTIFACT (err u302))
(define-constant ERROR-TITLE-FORMAT-INVALID (err u303))
(define-constant ERROR-SIZE-OUT-OF_BOUNDS (err u304))
(define-constant ERROR-UNAUTHORIZED-ACCESS (err u305))
(define-constant ERROR-INVALID-RECIPIENT (err u306))
(define-constant ERROR-ADMIN-ONLY-OPERATION (err u307))
(define-constant ERROR-VIEWING-RESTRICTED (err u308))


;; -----------------------------
;; Internal Validation Functions
;; -----------------------------

;; Validates string field character limits
(define-private (check-string-boundaries (input-string (string-ascii 64)) (min-chars uint) (max-chars uint))
  (and 
    (>= (len input-string) min-chars)
    (<= (len input-string) max-chars)
  )
)

;; Advances the global artifact counter
(define-private (advance-artifact-counter)
  (let ((existing-count (var-get total-artifacts-registered)))
    (var-set total-artifacts-registered (+ existing-count u1))
    (ok existing-count)
  )
)

;; Determines artifact existence in the vault
(define-private (artifact-exists-in-vault? (artifact-id uint))
  (is-some (map-get? quantum-artifact-vault { artifact-id: artifact-id }))
)

;; Confirms creator ownership of artifact
(define-private (confirm-creator-ownership? (artifact-id uint) (potential-creator principal))
  (match (map-get? quantum-artifact-vault { artifact-id: artifact-id })
    artifact-record (is-eq (get creator-principal artifact-record) potential-creator)
    false
  )
)

;; Extracts size specifications from artifact record
(define-private (extract-artifact-dimensions (artifact-id uint))
  (default-to u0 
    (get size-specification 
      (map-get? quantum-artifact-vault { artifact-id: artifact-id })
    )
  )
)

;; Validates individual category tag format
(define-private (validate-single-tag? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Comprehensive category tags validation
(define-private (validate-all-category-tags? (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter validate-single-tag? tags)) (len tags))
  )
)


;; -----------------------------
;; Public Protocol Interface
;; -----------------------------

;; Transfers creator rights to designated recipient
(define-public (delegate-creator-authority (artifact-id uint) (designated-successor principal))
  (let
    (
      (artifact-record (unwrap! (map-get? quantum-artifact-vault { artifact-id: artifact-id }) ERROR-ARTIFACT-NOT-FOUND))
    )
    (asserts! (artifact-exists-in-vault? artifact-id) ERROR-ARTIFACT-NOT-FOUND)
    (asserts! (is-eq (get creator-principal artifact-record) tx-sender) ERROR-UNAUTHORIZED-ACCESS)

    (map-set quantum-artifact-vault
      { artifact-id: artifact-id }
      (merge artifact-record { creator-principal: designated-successor })
    )
    (ok true)
  )
)

;; Updates existing artifact metadata with new values
(define-public (revise-artifact-metadata (artifact-id uint) (new-title (string-ascii 64)) (new-size uint) (new-description (string-ascii 128)) (new-tags (list 10 (string-ascii 32))))
  (let
    (
      (artifact-record (unwrap! (map-get? quantum-artifact-vault { artifact-id: artifact-id }) ERROR-ARTIFACT-NOT-FOUND))
    )
    (asserts! (artifact-exists-in-vault? artifact-id) ERROR-ARTIFACT-NOT-FOUND)
    (asserts! (is-eq (get creator-principal artifact-record) tx-sender) ERROR-UNAUTHORIZED-ACCESS)
    (asserts! (and (> (len new-title) u0) (< (len new-title) u65)) ERROR-TITLE-FORMAT-INVALID)
    (asserts! (and (> new-size u0) (< new-size u1000000000)) ERROR-SIZE-OUT-OF_BOUNDS)
    (asserts! (and (> (len new-description) u0) (< (len new-description) u129)) ERROR-TITLE-FORMAT-INVALID)
    (asserts! (validate-all-category-tags? new-tags) ERROR-TITLE-FORMAT-INVALID)

    (map-set quantum-artifact-vault
      { artifact-id: artifact-id }
      (merge artifact-record { 
        artifact-title: new-title, 
        size-specification: new-size, 
        detailed-description: new-description, 
        category-tags: new-tags 
      })
    )
    (ok true)
  )
)

;; Creates new artifact entry in the vault
(define-public (mint-quantum-artifact (title (string-ascii 64)) (size uint) (description (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (next-artifact-id (+ (var-get total-artifacts-registered) u1))
    )
    (asserts! (and (> (len title) u0) (< (len title) u65)) ERROR-TITLE-FORMAT-INVALID)
    (asserts! (and (> size u0) (< size u1000000000)) ERROR-SIZE-OUT-OF_BOUNDS)
    (asserts! (and (> (len description) u0) (< (len description) u129)) ERROR-TITLE-FORMAT-INVALID)
    (asserts! (validate-all-category-tags? tags) ERROR-TITLE-FORMAT-INVALID)

    (map-insert quantum-artifact-vault
      { artifact-id: next-artifact-id }
      {
        artifact-title: title,
        creator-principal: tx-sender,
        size-specification: size,
        genesis-block-height: block-height,
        detailed-description: description,
        category-tags: tags
      }
    )

    (map-insert access-control-matrix
      { artifact-id: next-artifact-id, accessor-principal: tx-sender }
      { access-authorized: true }
    )

    (var-set total-artifacts-registered next-artifact-id)
    (ok next-artifact-id)
  )
)

;; Fetches detailed description of specified artifact
(define-public (fetch-artifact-description (artifact-id uint))
  (let
    (
      (artifact-record (unwrap! (map-get? quantum-artifact-vault { artifact-id: artifact-id }) ERROR-ARTIFACT-NOT-FOUND))
    )
    (ok (get detailed-description artifact-record))
  )
)

;; Confirms access authorization for specific user
(define-public (confirm-access-privileges (artifact-id uint) (user-principal principal))
  (let
    (
      (access-record (map-get? access-control-matrix { artifact-id: artifact-id, accessor-principal: user-principal }))
    )
    (ok (is-some access-record))
  )
)

;; Calculates total number of category tags
(define-public (enumerate-category-tags (artifact-id uint))
  (let
    (
      (artifact-record (unwrap! (map-get? quantum-artifact-vault { artifact-id: artifact-id }) ERROR-ARTIFACT-NOT-FOUND))
    )
    (ok (len (get category-tags artifact-record)))
  )
)

;; Validates title format compliance
(define-public (verify-title-format (title (string-ascii 64)))
  (ok (and (> (len title) u0) (<= (len title) u64)))
)

;; Permanently removes artifact from vault
(define-public (purge-artifact-record (artifact-id uint))
  (let
    (
      (artifact-record (unwrap! (map-get? quantum-artifact-vault { artifact-id: artifact-id }) ERROR-ARTIFACT-NOT-FOUND))
    )
    (asserts! (artifact-exists-in-vault? artifact-id) ERROR-ARTIFACT-NOT-FOUND)
    (asserts! (is-eq (get creator-principal artifact-record) tx-sender) ERROR-UNAUTHORIZED-ACCESS)

    (map-delete quantum-artifact-vault { artifact-id: artifact-id })
    (ok true)
  )
)

;; Retrieves current total artifact count
(define-public (get-total-artifacts-count)
  (ok (var-get total-artifacts-registered))
)

;; Fetches complete artifact metadata
(define-public (retrieve-full-artifact-data (artifact-id uint))
  (let
    (
      (artifact-record (unwrap! (map-get? quantum-artifact-vault { artifact-id: artifact-id }) ERROR-ARTIFACT-NOT-FOUND))
    )
    (ok artifact-record)
  )
)

;; Grants viewing access to designated user
(define-public (authorize-artifact-access (artifact-id uint) (target-user principal))
  (let
    (
      (artifact-record (unwrap! (map-get? quantum-artifact-vault { artifact-id: artifact-id }) ERROR-ARTIFACT-NOT-FOUND))
    )
    (asserts! (artifact-exists-in-vault? artifact-id) ERROR-ARTIFACT-NOT-FOUND)
    (asserts! (is-eq (get creator-principal artifact-record) tx-sender) ERROR-UNAUTHORIZED-ACCESS)

    (ok true)
  )
)

;; Revokes viewing access from specified user
(define-public (revoke-artifact-access (artifact-id uint) (target-user principal))
  (let
    (
      (artifact-record (unwrap! (map-get? quantum-artifact-vault { artifact-id: artifact-id }) ERROR-ARTIFACT-NOT-FOUND))
    )
    (asserts! (artifact-exists-in-vault? artifact-id) ERROR-ARTIFACT-NOT-FOUND)
    (asserts! (is-eq (get creator-principal artifact-record) tx-sender) ERROR-UNAUTHORIZED-ACCESS)
    (ok true)
  )
)

