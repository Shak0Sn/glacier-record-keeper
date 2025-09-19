;; glacier-record-keeper
;; Handles unique digital artifacts with comprehensive metadata and permission structures

;; -----------------------------
;; CORE PROTOCOL CONSTANTS
;; -----------------------------

;; Response codes for various operational outcomes
(define-constant ERROR-ARTIFACT-NOT-FOUND (err u301))
(define-constant ERROR-UNAUTHORIZED-ACCESS (err u307))
(define-constant ERROR-DUPLICATE-ENTRY (err u302))
(define-constant ERROR-INVALID-IDENTIFIER (err u303))
(define-constant ERROR-METRIC-OUT-OF-BOUNDS (err u304))
(define-constant ERROR-PERMISSION-DENIED (err u305))
(define-constant ERROR-TARGET-INVALID (err u306))
(define-constant ERROR-VIEW-RESTRICTED (err u308))

;; Protocol administrator designation
(define-constant NEXUS-CONTROLLER tx-sender)

;; -----------------------------
;; PROTOCOL STATE VARIABLES
;; -----------------------------

;; Global counter for registered digital artifacts
(define-data-var total-artifacts-registered uint u0)

;; -----------------------------
;; STORAGE MAPPINGS
;; -----------------------------

;; Core artifact metadata storage structure
(define-map digital-artifact-vault
  { artifact-index: uint }
  {
    identifier-label: (string-ascii 64),
    creator-address: principal,
    measurement-value: uint,
    genesis-block: uint,
    supplemental-info: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Access control matrix for artifact permissions  
(define-map access-control-matrix
  { artifact-index: uint, entity: principal }
  { viewing-enabled: bool }
)

;; -----------------------------
;; INTERNAL VALIDATION LOGIC
;; -----------------------------

;; Confirms existence of artifact in vault
(define-private (artifact-registered? (artifact-index uint))
  (is-some (map-get? digital-artifact-vault { artifact-index: artifact-index }))
)

;; Validates creator ownership of specified artifact
(define-private (is-creator-of-artifact? (artifact-index uint) (creator-address principal))
  (match (map-get? digital-artifact-vault { artifact-index: artifact-index })
    artifact-data (is-eq (get creator-address artifact-data) creator-address)
    false
  )
)

;; Extracts measurement value from artifact record
(define-private (extract-measurement (artifact-index uint))
  (default-to u0 
    (get measurement-value 
      (map-get? digital-artifact-vault { artifact-index: artifact-index })
    )
  )
)

;; Verifies single classification tag format compliance
(define-private (tag-format-valid? (classification-tag (string-ascii 32)))
  (and 
    (> (len classification-tag) u0)
    (< (len classification-tag) u33)
  )
)

;; Validates entire classification tag collection
(define-private (validate-tag-collection? (classification-tags (list 10 (string-ascii 32))))
  (and
    (> (len classification-tags) u0)
    (<= (len classification-tags) u10)
    (is-eq (len (filter tag-format-valid? classification-tags)) (len classification-tags))
  )
)

;; Performs string length boundary validation
(define-private (check-text-boundaries (text-value (string-ascii 64)) (min-boundary uint) (max-boundary uint))
  (and 
    (>= (len text-value) min-boundary)
    (<= (len text-value) max-boundary)
  )
)

;; Advances artifact counter and returns incremented value
(define-private (advance-artifact-counter)
  (let ((current-count (var-get total-artifacts-registered)))
    (var-set total-artifacts-registered (+ current-count u1))
    (ok current-count)
  )
)

;; -----------------------------
;; PUBLIC PROTOCOL FUNCTIONS
;; -----------------------------

;; Registers new digital artifact in the quantum vault
(define-public (create-digital-artifact (identifier-label (string-ascii 64)) (measurement-value uint) (supplemental-info (string-ascii 128)) (classification-tags (list 10 (string-ascii 32))))
  (let
    (
      (next-artifact-index (+ (var-get total-artifacts-registered) u1))
    )
    ;; Execute comprehensive input validation
    (asserts! (and (> (len identifier-label) u0) (< (len identifier-label) u65)) ERROR-INVALID-IDENTIFIER)
    (asserts! (and (> measurement-value u0) (< measurement-value u1000000000)) ERROR-METRIC-OUT-OF-BOUNDS)
    (asserts! (and (> (len supplemental-info) u0) (< (len supplemental-info) u129)) ERROR-INVALID-IDENTIFIER)
    (asserts! (validate-tag-collection? classification-tags) ERROR-INVALID-IDENTIFIER)

    ;; Store artifact data in vault
    (map-insert digital-artifact-vault
      { artifact-index: next-artifact-index }
      {
        identifier-label: identifier-label,
        creator-address: tx-sender,
        measurement-value: measurement-value,
        genesis-block: block-height,
        supplemental-info: supplemental-info,
        classification-tags: classification-tags
      }
    )

    ;; Grant initial access permissions to creator
    (map-insert access-control-matrix
      { artifact-index: next-artifact-index, entity: tx-sender }
      { viewing-enabled: true }
    )

    ;; Update global artifact counter
    (var-set total-artifacts-registered next-artifact-index)
    (ok next-artifact-index)
  )
)

;; Retrieves supplemental information for specified artifact
(define-public (query-artifact-info (artifact-index uint))
  (let
    (
      (artifact-data (unwrap! (map-get? digital-artifact-vault { artifact-index: artifact-index }) ERROR-ARTIFACT-NOT-FOUND))
    )
    (ok (get supplemental-info artifact-data))
  )
)

;; Verifies entity access permissions for artifact
(define-public (check-access-rights (artifact-index uint) (entity principal))
  (let
    (
      (permission-data (map-get? access-control-matrix { artifact-index: artifact-index, entity: entity }))
    )
    (ok (is-some permission-data))
  )
)

;; Calculates total classification tags for artifact
(define-public (calculate-tag-count (artifact-index uint))
  (let
    (
      (artifact-data (unwrap! (map-get? digital-artifact-vault { artifact-index: artifact-index }) ERROR-ARTIFACT-NOT-FOUND))
    )
    (ok (len (get classification-tags artifact-data)))
  )
)

;; Validates identifier label format requirements
(define-public (verify-identifier-format (identifier-label (string-ascii 64)))
  (ok (and (> (len identifier-label) u0) (<= (len identifier-label) u64)))
)

;; Transfers artifact ownership to different entity
(define-public (reassign-artifact-ownership (artifact-index uint) (new-creator principal))
  (let
    (
      (artifact-data (unwrap! (map-get? digital-artifact-vault { artifact-index: artifact-index }) ERROR-ARTIFACT-NOT-FOUND))
    )
    (asserts! (artifact-registered? artifact-index) ERROR-ARTIFACT-NOT-FOUND)
    (asserts! (is-eq (get creator-address artifact-data) tx-sender) ERROR-PERMISSION-DENIED)

    ;; Execute ownership transfer
    (map-set digital-artifact-vault
      { artifact-index: artifact-index }
      (merge artifact-data { creator-address: new-creator })
    )
    (ok true)
  )
)

;; Performs comprehensive artifact metadata modification
(define-public (update-artifact-metadata (artifact-index uint) (new-identifier (string-ascii 64)) (new-measurement uint) (new-info (string-ascii 128)) (new-tags (list 10 (string-ascii 32))))
  (let
    (
      (artifact-data (unwrap! (map-get? digital-artifact-vault { artifact-index: artifact-index }) ERROR-ARTIFACT-NOT-FOUND))
    )
    ;; Execute all validation procedures
    (asserts! (artifact-registered? artifact-index) ERROR-ARTIFACT-NOT-FOUND)
    (asserts! (is-eq (get creator-address artifact-data) tx-sender) ERROR-PERMISSION-DENIED)
    (asserts! (and (> (len new-identifier) u0) (< (len new-identifier) u65)) ERROR-INVALID-IDENTIFIER)
    (asserts! (and (> new-measurement u0) (< new-measurement u1000000000)) ERROR-METRIC-OUT-OF-BOUNDS)
    (asserts! (and (> (len new-info) u0) (< (len new-info) u129)) ERROR-INVALID-IDENTIFIER)
    (asserts! (validate-tag-collection? new-tags) ERROR-INVALID-IDENTIFIER)

    ;; Apply metadata updates
    (map-set digital-artifact-vault
      { artifact-index: artifact-index }
      (merge artifact-data { 
        identifier-label: new-identifier, 
        measurement-value: new-measurement, 
        supplemental-info: new-info, 
        classification-tags: new-tags 
      })
    )
    (ok true)
  )
)

;; Executes permanent artifact removal from vault
(define-public (purge-artifact (artifact-index uint))
  (let
    (
      (artifact-data (unwrap! (map-get? digital-artifact-vault { artifact-index: artifact-index }) ERROR-ARTIFACT-NOT-FOUND))
    )
    (asserts! (artifact-registered? artifact-index) ERROR-ARTIFACT-NOT-FOUND)
    (asserts! (is-eq (get creator-address artifact-data) tx-sender) ERROR-PERMISSION-DENIED)

    ;; Execute vault removal operation
    (map-delete digital-artifact-vault { artifact-index: artifact-index })
    (ok true)
  )
)

