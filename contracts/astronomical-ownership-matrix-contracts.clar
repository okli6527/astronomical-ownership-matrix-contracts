;; astronomical-ownership-matrix - Matrix of astronomical ownership

;; Error definitions
(define-constant ERR_ITEM_MISSING (err u401))
(define-constant ERR_ALREADY_EXISTS (err u402))
(define-constant ERR_INVALID_STRING (err u403))
(define-constant ERR_VALUE_OUT_OF_RANGE (err u404))
(define-constant ERR_ACCESS_DENIED (err u405))
(define-constant ERR_LOCATION_INVALID (err u406))
(define-constant ERR_NOT_AVAILABLE (err u407))
(define-constant ERR_ACCESS_REVOKED (err u408))
(define-constant ERR_VALIDATION_ERROR (err u409))
(define-constant ERR_INVALID_ADDRESS (err u410))
(define-constant ERR_ALREADY_IN_SET (err u411))
(define-constant ERR_NOT_IN_SET (err u412))

;; Contract deployer with admin rights
(define-constant ADMIN_ADDRESS tx-sender)

;; Global ID tracker
(define-data-var next-item-id uint u0)

;; Primary storage for astronomical entities
(define-map entity-storage
  { item-id: uint }
  {
    title: (string-ascii 64),
    owner: principal,
    weight: uint,
    created-at: uint,
    position: (string-ascii 32),
    notes: (string-ascii 128),
    tags: (list 10 (string-ascii 32))
  }
)

;; Access control mapping
(define-map access-grants
  { item-id: uint, viewer: principal }
  { 
    is-granted: bool,
    granted-by: principal,
    granted-at: uint
  }
)

;; User tracking system
(define-map user-tracking
  { user: principal, item-id: uint }
  {
    added-at: uint,
    modified-at: uint
  }
)

;; Retrieve weight from storage
(define-private (fetch-weight (item-id uint))
  (default-to u0 
    (get weight 
      (map-get? entity-storage { item-id: item-id })
    )
  )
)

;; Validate single tag format
(define-private (tag-is-valid (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Validate complete tag list
(define-private (tags-are-valid (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter tag-is-valid tags)) (len tags))
  )
)

;; Check if item exists
(define-private (item-exists (item-id uint))
  (is-some (map-get? entity-storage { item-id: item-id }))
)

;; Verify ownership
(define-private (is-owner (item-id uint) (user principal))
  (match (map-get? entity-storage { item-id: item-id })
    record (is-eq (get owner record) user)
    false
  )
)

;; Validate principal address
(define-private (valid-principal (addr principal))
  (not (is-eq addr 'ST000000000000000000002AMW42H))
)

;; Check access permission
(define-private (has-access (item-id uint) (user principal))
  (match (map-get? access-grants { item-id: item-id, viewer: user })
    grant (get is-granted grant)
    false
  )
)

;; Check tracking membership
(define-private (in-tracking (item-id uint) (user principal))
  (is-some (map-get? user-tracking { user: user, item-id: item-id }))
)

;; Create new astronomical entity
(define-public (create-entity 
  (title (string-ascii 64)) 
  (weight uint) 
  (position (string-ascii 32)) 
  (notes (string-ascii 128)) 
  (tags (list 10 (string-ascii 32))))
  (let
    (
      (item-id (+ (var-get next-item-id) u1))
    )
    (asserts! (and (> (len title) u0) (< (len title) u65)) ERR_INVALID_STRING)
    (asserts! (and (> weight u0) (< weight u1000000000)) ERR_VALUE_OUT_OF_RANGE)
    (asserts! (and (> (len position) u0) (< (len position) u33)) ERR_LOCATION_INVALID)
    (asserts! (and (> (len notes) u0) (< (len notes) u129)) ERR_INVALID_STRING)
    (asserts! (tags-are-valid tags) ERR_INVALID_STRING)

    (map-insert entity-storage
      { item-id: item-id }
      {
        title: title,
        owner: tx-sender,
        weight: weight,
        created-at: block-height,
        position: position,
        notes: notes,
        tags: tags
      }
    )

    (map-insert access-grants
      { item-id: item-id, viewer: tx-sender }
      { 
        is-granted: true,
        granted-by: tx-sender,
        granted-at: block-height
      }
    )

    (var-set next-item-id item-id)
    (ok item-id)
  )
)

;; Modify entity data
(define-public (modify-entity 
  (item-id uint) 
  (new-title (string-ascii 64)) 
  (new-weight uint) 
  (new-position (string-ascii 32)) 
  (new-notes (string-ascii 128)) 
  (new-tags (list 10 (string-ascii 32))))
  (let
    (
      (record (unwrap! (map-get? entity-storage { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (is-eq (get owner record) tx-sender) ERR_ACCESS_DENIED)
    (asserts! (and (> (len new-title) u0) (< (len new-title) u65)) ERR_INVALID_STRING)
    (asserts! (and (> new-weight u0) (< new-weight u1000000000)) ERR_VALUE_OUT_OF_RANGE)
    (asserts! (and (> (len new-position) u0) (< (len new-position) u33)) ERR_LOCATION_INVALID)
    (asserts! (and (> (len new-notes) u0) (< (len new-notes) u129)) ERR_INVALID_STRING)
    (asserts! (tags-are-valid new-tags) ERR_INVALID_STRING)

    (map-set entity-storage
      { item-id: item-id }
      (merge record { 
        title: new-title, 
        weight: new-weight, 
        position: new-position, 
        notes: new-notes, 
        tags: new-tags 
      })
    )
    (ok true)
  )
)

;; Remove entity from registry
(define-public (remove-entity (item-id uint))
  (let
    (
      (record (unwrap! (map-get? entity-storage { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (is-eq (get owner record) tx-sender) ERR_ACCESS_DENIED)

    (map-delete entity-storage { item-id: item-id })
    (ok true)
  )
)

;; Transfer ownership
(define-public (transfer-ownership (item-id uint) (new-owner principal))
  (let
    (
      (record (unwrap! (map-get? entity-storage { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (is-owner item-id tx-sender) ERR_ACCESS_DENIED)
    (asserts! (not (is-eq new-owner tx-sender)) ERR_VALIDATION_ERROR)
    (asserts! (valid-principal new-owner) ERR_INVALID_ADDRESS)

    (map-set entity-storage
      { item-id: item-id }
      (merge record { owner: new-owner })
    )

    (map-set access-grants
      { item-id: item-id, viewer: new-owner }
      {
        is-granted: true,
        granted-by: tx-sender,
        granted-at: block-height
      }
    )
    (ok true)
  )
)

;; Admin override for ownership
(define-public (admin-override 
  (item-id uint) 
  (new-owner principal) 
  (reason (string-ascii 64)))
  (let
    (
      (record (unwrap! (map-get? entity-storage { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (is-eq tx-sender ADMIN_ADDRESS) ERR_ACCESS_DENIED)
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (valid-principal new-owner) ERR_INVALID_ADDRESS)
    (asserts! (and (> (len reason) u0) (< (len reason) u65)) ERR_INVALID_STRING)
    (asserts! (not (is-eq new-owner (get owner record))) ERR_VALIDATION_ERROR)

    (map-set entity-storage
      { item-id: item-id }
      (merge record { owner: new-owner })
    )

    (map-set access-grants
      { item-id: item-id, viewer: new-owner }
      {
        is-granted: true,
        granted-by: ADMIN_ADDRESS,
        granted-at: block-height
      }
    )
    (ok true)
  )
)

;; Grant access to viewer
(define-public (grant-access (item-id uint) (viewer principal))
  (let
    (
      (record (unwrap! (map-get? entity-storage { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (is-owner item-id tx-sender) ERR_ACCESS_DENIED)
    (asserts! (not (is-eq viewer tx-sender)) ERR_VALIDATION_ERROR)

    (map-set access-grants
      { item-id: item-id, viewer: viewer }
      { 
        is-granted: true,
        granted-by: tx-sender,
        granted-at: block-height
      }
    )
    (ok true)
  )
)

;; Revoke viewer access
(define-public (revoke-access (item-id uint) (viewer principal))
  (let
    (
      (record (unwrap! (map-get? entity-storage { item-id: item-id }) ERR_ITEM_MISSING))
      (grant (unwrap! (map-get? access-grants { item-id: item-id, viewer: viewer }) ERR_ACCESS_DENIED))
    )
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (is-owner item-id tx-sender) ERR_ACCESS_DENIED)
    (asserts! (not (is-eq viewer tx-sender)) ERR_VALIDATION_ERROR)

    (map-delete access-grants { item-id: item-id, viewer: viewer })

    (if (in-tracking item-id viewer)
      (map-delete user-tracking { user: viewer, item-id: item-id })
      true
    )
    (ok true)
  )
)

;; Clear all access grants
(define-public (clear-all-access (item-id uint))
  (let
    (
      (record (unwrap! (map-get? entity-storage { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (is-owner item-id tx-sender) ERR_ACCESS_DENIED)

    (map-set access-grants
      { item-id: item-id, viewer: tx-sender }
      { 
        is-granted: true,
        granted-by: tx-sender,
        granted-at: block-height
      }
    )
    (ok true)
  )
)

;; Add to user tracking
(define-public (add-to-tracking (item-id uint))
  (let
    (
      (record (unwrap! (map-get? entity-storage { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (has-access item-id tx-sender) ERR_ACCESS_REVOKED)
    (asserts! (not (in-tracking item-id tx-sender)) ERR_ALREADY_IN_SET)

    (map-insert user-tracking
      { user: tx-sender, item-id: item-id }
      {
        added-at: block-height,
        modified-at: block-height
      }
    )
    (ok true)
  )
)

;; Remove from user tracking
(define-public (remove-from-tracking (item-id uint))
  (let
    (
      (record (unwrap! (map-get? entity-storage { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (in-tracking item-id tx-sender) ERR_NOT_IN_SET)

    (map-delete user-tracking { user: tx-sender, item-id: item-id })
    (ok true)
  )
)

;; Execute security verification
(define-public (execute-security-check 
  (item-id uint) 
  (auth-code uint) 
  (operation (string-ascii 32)))
  (let
    (
      (record (unwrap! (map-get? entity-storage { item-id: item-id }) ERR_ITEM_MISSING))
      (grant (unwrap! (map-get? access-grants { item-id: item-id, viewer: tx-sender }) ERR_ACCESS_REVOKED))
      (hash-value (+ item-id block-height (get weight record)))
    )
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (has-access item-id tx-sender) ERR_ACCESS_REVOKED)
    (asserts! (and (> (len operation) u0) (< (len operation) u33)) ERR_INVALID_STRING)
    (asserts! (> auth-code u0) ERR_VALIDATION_ERROR)
    (asserts! (is-eq (mod hash-value u1000) (mod auth-code u1000)) ERR_VALIDATION_ERROR)

    (map-set access-grants
      { item-id: item-id, viewer: tx-sender }
      (merge grant { granted-at: block-height })
    )

    (ok hash-value)
  )
)

;; Log interaction for audit
(define-public (log-audit-entry 
  (item-id uint) 
  (category (string-ascii 32)) 
  (description (string-ascii 96)))
  (let
    (
      (record (unwrap! (map-get? entity-storage { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (has-access item-id tx-sender) ERR_ACCESS_REVOKED)
    (asserts! (and (> (len category) u0) (< (len category) u33)) ERR_INVALID_STRING)
    (asserts! (and (> (len description) u0) (< (len description) u97)) ERR_INVALID_STRING)

    (map-set access-grants
      { item-id: item-id, viewer: tx-sender }
      { 
        is-granted: true,
        granted-by: tx-sender,
        granted-at: block-height
      }
    )

    (ok block-height)
  )
)

;; Validate entity integrity
(define-public (validate-integrity (item-id uint))
  (let
    (
      (record (unwrap! (map-get? entity-storage { item-id: item-id }) ERR_ITEM_MISSING))
      (owner-grant (map-get? access-grants { item-id: item-id, viewer: (get owner record) }))
    )
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (is-owner item-id tx-sender) ERR_ACCESS_DENIED)
    (asserts! (is-some owner-grant) ERR_ACCESS_REVOKED)
    (asserts! (and (> (len (get title record)) u0) (< (len (get title record)) u65)) ERR_INVALID_STRING)
    (asserts! (and (> (get weight record) u0) (< (get weight record) u1000000000)) ERR_VALUE_OUT_OF_RANGE)
    (asserts! (and (> (len (get position record)) u0) (< (len (get position record)) u33)) ERR_LOCATION_INVALID)
    (asserts! (and (> (len (get notes record)) u0) (< (len (get notes record)) u129)) ERR_INVALID_STRING)
    (asserts! (tags-are-valid (get tags record)) ERR_INVALID_STRING)

    (ok true)
  )
)


