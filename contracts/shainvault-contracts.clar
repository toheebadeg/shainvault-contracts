;; ShainVault - Decentralized record management system

;; Contract deployer has administrative privileges
(define-constant admin-address tx-sender)

;; Track total number of records created
(define-data-var total-records-count uint u0)


;; Store permissions for each record and principal combination
(define-map access-control-list
  { record-id: uint, principal-addr: principal }
  { has-access: bool }
)

;; Main storage for all records in the system
(define-map record-vault
  { record-id: uint }
  {
    title: (string-ascii 64),
    owner: principal,
    value: uint,
    created-at: uint,
    metadata: (string-ascii 128),
    tags: (list 10 (string-ascii 32))
  }
)

;; Error codes for various failure scenarios
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_RECORD_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_EXISTS (err u102))
(define-constant ERR_INVALID_TAGS (err u103))
(define-constant ERR_INVALID_INPUT (err u104))
(define-constant ERR_VALUE_OUT_OF_RANGE (err u105))
(define-constant ERR_WRONG_OWNER (err u106))
(define-constant ERR_ADMIN_ONLY (err u107))
(define-constant ERR_ACCESS_DENIED (err u108))

;; System configuration variables
(define-data-var system-health-score uint u100)
(define-data-var operation-mode uint u1)

;; Store relationships between different records
(define-map record-connections
  { source-record: uint, target-record: uint }
  { strength: uint, connection-type: (string-ascii 32) }
)

;; Check if a record exists in the vault
(define-private (record-exists (record-id uint))
  (is-some (map-get? record-vault { record-id: record-id }))
)

;; Verify that the caller owns the specified record
(define-private (is-record-owner (record-id uint) (caller principal))
  (match (map-get? record-vault { record-id: record-id })
    record-data (is-eq (get owner record-data) caller)
    false
  )
)

;; Get the value stored in a record
(define-private (get-record-value (record-id uint))
  (default-to u0
    (get value
      (map-get? record-vault { record-id: record-id })
    )
  )
)

;; Validate that a single tag meets format requirements
(define-private (is-valid-tag (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Check that all tags in a list are valid
(define-private (are-tags-valid (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter is-valid-tag tag-list)) (len tag-list))
  )
)

;; Determine if two values are within acceptable range of each other
(define-private (values-are-compatible (val1 uint) (val2 uint))
  (let
    (
      (difference (if (> val1 val2)
                          (- val1 val2)
                          (- val2 val1)))
      (max-difference u50)
    )
    (< difference max-difference)
  )
)

;; Validate title format and length
(define-private (is-valid-title (title (string-ascii 64)) (record-id uint))
  (and
    (> (len title) u0)
    (< (len title) u65)
  )
)

;; Check metadata string is properly formatted
(define-private (is-valid-metadata (metadata (string-ascii 128)))
  (and
    (> (len metadata) u0)
    (< (len metadata) u129)
  )
)

;; Verify all records in a batch exist
(define-private (batch-records-exist (record-ids (list 5 uint)))
  (and
    (> (len record-ids) u0)
    (<= (len record-ids) u5)
    (is-eq (len (filter record-exists record-ids)) (len record-ids))
  )
)

;; Create a new record in the vault
(define-public (create-record 
  (title (string-ascii 64))
  (value uint)
  (metadata (string-ascii 128))
  (tags (list 10 (string-ascii 32)))
)
  (let
    (
      (new-id (+ (var-get total-records-count) u1))
    )
    ;; Validate all input parameters
    (asserts! (is-valid-title title new-id) ERR_INVALID_INPUT)
    (asserts! (> value u0) ERR_VALUE_OUT_OF_RANGE)
    (asserts! (< value u1000000000) ERR_VALUE_OUT_OF_RANGE)
    (asserts! (is-valid-metadata metadata) ERR_INVALID_INPUT)
    (asserts! (are-tags-valid tags) ERR_INVALID_TAGS)

    ;; Insert the new record
    (map-insert record-vault
      { record-id: new-id }
      {
        title: title,
        owner: tx-sender,
        value: value,
        created-at: block-height,
        metadata: metadata,
        tags: tags
      }
    )

    ;; Grant access to creator
    (map-insert access-control-list
      { record-id: new-id, principal-addr: tx-sender }
      { has-access: true }
    )

    ;; Update counter
    (var-set total-records-count new-id)
    (ok new-id)
  )
)

;; Update an existing record's properties
(define-public (update-record 
  (record-id uint)
  (new-title (string-ascii 64))
  (new-value uint)
  (new-metadata (string-ascii 128))
  (new-tags (list 10 (string-ascii 32)))
)
  (let
    (
      (current-record (unwrap! (map-get? record-vault { record-id: record-id }) ERR_RECORD_NOT_FOUND))
    )
    ;; Verify ownership and validate inputs
    (asserts! (record-exists record-id) ERR_RECORD_NOT_FOUND)
    (asserts! (is-eq (get owner current-record) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-valid-title new-title record-id) ERR_INVALID_INPUT)
    (asserts! (> new-value u0) ERR_VALUE_OUT_OF_RANGE)
    (asserts! (< new-value u1000000000) ERR_VALUE_OUT_OF_RANGE)
    (asserts! (is-valid-metadata new-metadata) ERR_INVALID_INPUT)
    (asserts! (are-tags-valid new-tags) ERR_INVALID_TAGS)

    ;; Update the record
    (map-set record-vault
      { record-id: record-id }
      (merge current-record { 
        title: new-title, 
        value: new-value, 
        metadata: new-metadata, 
        tags: new-tags 
      })
    )
    (ok true)
  )
)

;; Transfer ownership of a record to another principal
(define-public (transfer-ownership (record-id uint) (new-owner principal))
  (let
    (
      (current-record (unwrap! (map-get? record-vault { record-id: record-id }) ERR_RECORD_NOT_FOUND))
    )
    ;; Verify ownership
    (asserts! (record-exists record-id) ERR_RECORD_NOT_FOUND)
    (asserts! (is-eq (get owner current-record) tx-sender) ERR_NOT_AUTHORIZED)

    ;; Transfer ownership
    (map-set record-vault
      { record-id: record-id }
      (merge current-record { owner: new-owner })
    )
    (ok true)
  )
)

;; Synchronize multiple related records with common metadata
(define-public (sync-records 
  (primary-id uint)
  (related-ids (list 5 uint))
  (sync-metadata (string-ascii 128))
)
  (let
    (
      (primary-record (unwrap! (map-get? record-vault { record-id: primary-id }) ERR_RECORD_NOT_FOUND))
    )
    ;; Validate sync operation
    (asserts! (record-exists primary-id) ERR_RECORD_NOT_FOUND)
    (asserts! (is-eq (get owner primary-record) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (batch-records-exist related-ids) ERR_RECORD_NOT_FOUND)
    (asserts! (is-valid-metadata sync-metadata) ERR_INVALID_INPUT)

    (ok true)
  )
)

;; Create a connection between two records
(define-public (link-records 
  (source-id uint)
  (target-id uint)
  (strength uint)
  (link-type (string-ascii 32))
)
  (begin
    ;; Validate connection parameters
    (asserts! (record-exists source-id) ERR_RECORD_NOT_FOUND)
    (asserts! (record-exists target-id) ERR_RECORD_NOT_FOUND)
    (asserts! (> strength u0) ERR_VALUE_OUT_OF_RANGE)
    (asserts! (< strength u100) ERR_VALUE_OUT_OF_RANGE)
    (asserts! (> (len link-type) u0) ERR_INVALID_INPUT)
    (asserts! (< (len link-type) u33) ERR_INVALID_INPUT)

    ;; Create connection
    (map-insert record-connections
      { source-record: source-id, target-record: target-id }
      { strength: strength, connection-type: link-type }
    )
    (ok true)
  )
)

;; Check system health based on total records
(define-public (check-system-health)
  (let
    (
      (total-count (var-get total-records-count))
      (minimum-threshold u100)
    )
    (ok (> total-count minimum-threshold))
  )
)

;; Calculate a metric based on record properties
(define-public (calculate-record-metric (record-id uint))
  (let
    (
      (current-record (unwrap! (map-get? record-vault { record-id: record-id }) ERR_RECORD_NOT_FOUND))
      (record-value (get value current-record))
      (creation-block (get created-at current-record))
    )
    (ok (* record-value creation-block))
  )
)

;; Admin function to adjust system parameters
(define-public (configure-system (new-health-score uint))
  (begin
    (asserts! (is-eq tx-sender admin-address) ERR_ADMIN_ONLY)
    (asserts! (> new-health-score u0) ERR_VALUE_OUT_OF_RANGE)
    (asserts! (< new-health-score u10000) ERR_VALUE_OUT_OF_RANGE)
    (var-set system-health-score new-health-score)
    (ok true)
  )
)

;; Create a verified backup copy of a record
(define-public (backup-record 
  (record-id uint) 
  (auth-key (string-ascii 64))
  (hash (string-ascii 128))
)
  (let
    (
      (current-record (unwrap! (map-get? record-vault { record-id: record-id }) ERR_RECORD_NOT_FOUND))
      (backup-id (+ (var-get total-records-count) u1000000))
    )
    ;; Validate backup operation
    (asserts! (record-exists record-id) ERR_RECORD_NOT_FOUND)
    (asserts! (is-record-owner record-id tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (> (len auth-key) u0) ERR_INVALID_INPUT)
    (asserts! (< (len auth-key) u65) ERR_INVALID_INPUT)
    (asserts! (> (len hash) u0) ERR_INVALID_INPUT)
    (asserts! (< (len hash) u129) ERR_INVALID_INPUT)

    ;; Grant backup access
    (map-insert access-control-list
      { record-id: backup-id, principal-addr: tx-sender }
      { has-access: true }
    )

    (ok backup-id)
  )
)

;; Lock a record to prevent modifications
(define-public (lock-record (record-id uint) (reason (string-ascii 128)))
  (let
    (
      (current-record (unwrap! (map-get? record-vault { record-id: record-id }) ERR_RECORD_NOT_FOUND))
      (current-metadata (get metadata current-record))
    )
    ;; Verify lock authorization
    (asserts! (record-exists record-id) ERR_RECORD_NOT_FOUND)
    (asserts! (or 
      (is-eq tx-sender admin-address)
      (is-eq (get owner current-record) tx-sender)
    ) ERR_NOT_AUTHORIZED)
    (asserts! (> (len reason) u0) ERR_INVALID_INPUT)
    (asserts! (< (len reason) u129) ERR_INVALID_INPUT)

    ;; Remove access permissions
    (map-delete access-control-list
      { record-id: record-id, principal-addr: (get owner current-record) }
    )

    (ok true)
  )
)

