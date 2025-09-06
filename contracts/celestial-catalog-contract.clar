;; celestial-catalog-system

;; -----------------------------
;; CORE PROTOCOL CONSTANTS
;; -----------------------------
(define-constant PROTOCOL-MASTER tx-sender)

(define-constant ERR-ENTITY-NOT-FOUND (err u301))
(define-constant ERR-UNAUTHORIZED-OPERATION (err u305))
(define-constant ERR-INVALID-RECIPIENT (err u306))
(define-constant ERR-ENTITY-EXISTS (err u302))
(define-constant ERR-ACCESS-DENIED (err u308))
(define-constant ERR-ADMIN-ONLY (err u307))
(define-constant ERR-MALFORMED-IDENTIFIER (err u303))
(define-constant ERR-PARAMETER-OUT-OF-BOUNDS (err u304))

;; -----------------------------
;; STATE VARIABLES AND MAPPINGS
;; -----------------------------
(define-data-var total-entities-registered uint u0)

(define-map entity-metadata-store
  { entity-identifier: uint }
  {
    identifier-label: (string-ascii 64),
    originator: principal,
    magnitude-value: uint,
    creation-height: uint,
    descriptive-text: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

(define-map access-control-matrix
  { entity-identifier: uint, accessor: principal }
  { read-permission: bool }
)

;; -----------------------------
;; PRIVATE HELPER FUNCTIONS
;; -----------------------------
(define-private (entity-record-exists (entity-identifier uint))
  (is-some (map-get? entity-metadata-store { entity-identifier: entity-identifier }))
)

(define-private (confirm-originator-status (entity-identifier uint) (candidate principal))
  (match (map-get? entity-metadata-store { entity-identifier: entity-identifier })
    entity-data (is-eq (get originator entity-data) candidate)
    false
  )
)

(define-private (extract-magnitude-value (entity-identifier uint))
  (default-to u0 
    (get magnitude-value 
      (map-get? entity-metadata-store { entity-identifier: entity-identifier })
    )
  )
)

(define-private (validate-single-tag (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

(define-private (validate-tag-collection (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter validate-single-tag tags)) (len tags))
  )
)

(define-private (check-string-boundaries (text (string-ascii 64)) (min-bound uint) (max-bound uint))
  (and 
    (>= (len text) min-bound)
    (<= (len text) max-bound)
  )
)

(define-private (advance-entity-counter)
  (let ((current-count (var-get total-entities-registered)))
    (var-set total-entities-registered (+ current-count u1))
    (ok current-count)
  )
)

;; -----------------------------
;; PUBLIC INTERFACE METHODS
;; -----------------------------
(define-public (create-new-entity 
  (identifier-label (string-ascii 64)) 
  (magnitude-value uint) 
  (descriptive-text (string-ascii 128)) 
  (classification-tags (list 10 (string-ascii 32))))
  (let
    (
      (next-entity-id (+ (var-get total-entities-registered) u1))
    )
    (asserts! (and (> (len identifier-label) u0) (< (len identifier-label) u65)) ERR-MALFORMED-IDENTIFIER)
    (asserts! (and (> magnitude-value u0) (< magnitude-value u1000000000)) ERR-PARAMETER-OUT-OF-BOUNDS)
    (asserts! (and (> (len descriptive-text) u0) (< (len descriptive-text) u129)) ERR-MALFORMED-IDENTIFIER)
    (asserts! (validate-tag-collection classification-tags) ERR-MALFORMED-IDENTIFIER)

    (map-insert entity-metadata-store
      { entity-identifier: next-entity-id }
      {
        identifier-label: identifier-label,
        originator: tx-sender,
        magnitude-value: magnitude-value,
        creation-height: block-height,
        descriptive-text: descriptive-text,
        classification-tags: classification-tags
      }
    )

    (map-insert access-control-matrix
      { entity-identifier: next-entity-id, accessor: tx-sender }
      { read-permission: true }
    )

    (var-set total-entities-registered next-entity-id)
    (ok next-entity-id)
  )
)

(define-public (retrieve-entity-description (entity-identifier uint))
  (let
    (
      (entity-data (unwrap! (map-get? entity-metadata-store { entity-identifier: entity-identifier }) ERR-ENTITY-NOT-FOUND))
    )
    (ok (get descriptive-text entity-data))
  )
)

(define-public (check-access-rights (entity-identifier uint) (accessor principal))
  (let
    (
      (access-data (map-get? access-control-matrix { entity-identifier: entity-identifier, accessor: accessor }))
    )
    (ok (is-some access-data))
  )
)

(define-public (calculate-tag-count (entity-identifier uint))
  (let
    (
      (entity-data (unwrap! (map-get? entity-metadata-store { entity-identifier: entity-identifier }) ERR-ENTITY-NOT-FOUND))
    )
    (ok (len (get classification-tags entity-data)))
  )
)

(define-public (verify-identifier-format (identifier-label (string-ascii 64)))
  (ok (and (> (len identifier-label) u0) (<= (len identifier-label) u64)))
)

(define-public (reassign-entity-ownership (entity-identifier uint) (new-originator principal))
  (let
    (
      (entity-data (unwrap! (map-get? entity-metadata-store { entity-identifier: entity-identifier }) ERR-ENTITY-NOT-FOUND))
    )
    (asserts! (entity-record-exists entity-identifier) ERR-ENTITY-NOT-FOUND)
    (asserts! (is-eq (get originator entity-data) tx-sender) ERR-UNAUTHORIZED-OPERATION)

    (map-set entity-metadata-store
      { entity-identifier: entity-identifier }
      (merge entity-data { originator: new-originator })
    )
    (ok true)
  )
)

(define-public (update-entity-metadata 
  (entity-identifier uint) 
  (updated-label (string-ascii 64)) 
  (updated-magnitude uint) 
  (updated-description (string-ascii 128)) 
  (updated-tags (list 10 (string-ascii 32))))
  (let
    (
      (entity-data (unwrap! (map-get? entity-metadata-store { entity-identifier: entity-identifier }) ERR-ENTITY-NOT-FOUND))
    )
    (asserts! (entity-record-exists entity-identifier) ERR-ENTITY-NOT-FOUND)
    (asserts! (is-eq (get originator entity-data) tx-sender) ERR-UNAUTHORIZED-OPERATION)
    (asserts! (and (> (len updated-label) u0) (< (len updated-label) u65)) ERR-MALFORMED-IDENTIFIER)
    (asserts! (and (> updated-magnitude u0) (< updated-magnitude u1000000000)) ERR-PARAMETER-OUT-OF-BOUNDS)
    (asserts! (and (> (len updated-description) u0) (< (len updated-description) u129)) ERR-MALFORMED-IDENTIFIER)
    (asserts! (validate-tag-collection updated-tags) ERR-MALFORMED-IDENTIFIER)

    (map-set entity-metadata-store
      { entity-identifier: entity-identifier }
      (merge entity-data { 
        identifier-label: updated-label, 
        magnitude-value: updated-magnitude, 
        descriptive-text: updated-description, 
        classification-tags: updated-tags 
      })
    )
    (ok true)
  )
)

(define-public (delete-entity-record (entity-identifier uint))
  (let
    (
      (entity-data (unwrap! (map-get? entity-metadata-store { entity-identifier: entity-identifier }) ERR-ENTITY-NOT-FOUND))
    )
    (asserts! (entity-record-exists entity-identifier) ERR-ENTITY-NOT-FOUND)
    (asserts! (is-eq (get originator entity-data) tx-sender) ERR-UNAUTHORIZED-OPERATION)

    (map-delete entity-metadata-store { entity-identifier: entity-identifier })
    (ok true)
  )
)

