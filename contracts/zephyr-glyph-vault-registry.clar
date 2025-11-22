;; Zephyr-Glyph-Consortium
;; Decentralized registry system for managing unique asset entries with access governance

;; Deployer address stored as immutable reference
(define-constant VAULT_OPERATOR tx-sender)

;; Sequential identifier generator for entries
(define-data-var entry-counter uint u0)

;; Status codes for operation results
(define-constant ERR_ENTRY_NOT_FOUND (err u301))
(define-constant ERR_ENTRY_ALREADY_EXISTS (err u302))
(define-constant ERR_NAME_INVALID (err u303))
(define-constant ERR_MAGNITUDE_OUT_OF_RANGE (err u304))
(define-constant ERR_NOT_AUTHORIZED (err u305))
(define-constant ERR_SECTOR_MALFORMED (err u306))
(define-constant ERR_OPERATION_DENIED (err u307))
(define-constant ERR_ACCESS_DENIED (err u308))
(define-constant ERR_VALIDATION_FAILED (err u309))
(define-constant ERR_ADDRESS_MALFORMED (err u310))
(define-constant ERR_ALREADY_SUBSCRIBED (err u311))
(define-constant ERR_NOT_SUBSCRIBED (err u312))

;; Subscription tracking for entry observers
(define-map observer-subscriptions
  { observer-addr: principal, target-entry: uint }
  {
    subscription-start: uint,
    subscription-refresh: uint
  }
)

;; Access control matrix for entry visibility
(define-map access-grants
  { entry-id: uint, grantee-addr: principal }
  { 
    access-enabled: bool,
    issuer-addr: principal,
    issued-at-height: uint
  }
)

;; Core storage structure for vault entries
(define-map vault-entries
  { entry-id: uint }
  {
    entry-name: (string-ascii 64),
    keeper-addr: principal,
    magnitude-val: uint,
    registered-height: uint,
    sector-identifier: (string-ascii 32),
    summary-text: (string-ascii 128),
    marker-list: (list 10 (string-ascii 32))
  }
)

;; Validates individual marker string format
(define-private (validate-marker (marker-str (string-ascii 32)))
  (and 
    (> (len marker-str) u0)
    (< (len marker-str) u33)
  )
)

;; Validates complete marker collection
(define-private (validate-marker-collection (markers (list 10 (string-ascii 32))))
  (and
    (> (len markers) u0)
    (<= (len markers) u10)
    (is-eq (len (filter validate-marker markers)) (len markers))
  )
)

;; Checks if entry identifier exists in storage
(define-private (entry-exists (eid uint))
  (is-some (map-get? vault-entries { entry-id: eid }))
)

;; Verifies keeper ownership of entry
(define-private (is-entry-keeper (eid uint) (addr principal))
  (match (map-get? vault-entries { entry-id: eid })
    entry-data (is-eq (get keeper-addr entry-data) addr)
    false
  )
)

;; Validates principal address is not burn address
(define-private (is-address-valid (addr principal))
  (not (is-eq addr 'ST000000000000000000002AMW42H))
)

;; Checks if address has viewing access to entry
(define-private (can-view-entry (eid uint) (addr principal))
  (match (map-get? access-grants { entry-id: eid, grantee-addr: addr })
    grant-data (get access-enabled grant-data)
    false
  )
)

;; Determines if address is subscribed to entry
(define-private (is-subscribed (eid uint) (addr principal))
  (is-some (map-get? observer-subscriptions { observer-addr: addr, target-entry: eid }))
)

;; Registers a new vault entry with provided attributes
(define-public (create-vault-entry (name-input (string-ascii 64)) (magnitude-input uint) (sector-input (string-ascii 32)) 
                                   (summary-input (string-ascii 128)) (markers-input (list 10 (string-ascii 32))))
  (let
    (
      (new-id (+ (var-get entry-counter) u1))
    )
    (asserts! (> (len name-input) u0) ERR_NAME_INVALID)
    (asserts! (< (len name-input) u65) ERR_NAME_INVALID)
    (asserts! (> magnitude-input u0) ERR_MAGNITUDE_OUT_OF_RANGE)
    (asserts! (< magnitude-input u1000000000) ERR_MAGNITUDE_OUT_OF_RANGE)
    (asserts! (> (len sector-input) u0) ERR_SECTOR_MALFORMED)
    (asserts! (< (len sector-input) u33) ERR_SECTOR_MALFORMED)
    (asserts! (> (len summary-input) u0) ERR_NAME_INVALID)
    (asserts! (< (len summary-input) u129) ERR_NAME_INVALID)
    (asserts! (validate-marker-collection markers-input) ERR_NAME_INVALID)

    (map-insert vault-entries
      { entry-id: new-id }
      {
        entry-name: name-input,
        keeper-addr: tx-sender,
        magnitude-val: magnitude-input,
        registered-height: block-height,
        sector-identifier: sector-input,
        summary-text: summary-input,
        marker-list: markers-input
      }
    )
    (map-insert access-grants
      { entry-id: new-id, grantee-addr: tx-sender }
      { 
        access-enabled: true,
        issuer-addr: tx-sender,
        issued-at-height: block-height
      }
    )
    (var-set entry-counter new-id)
    (ok new-id)
  )
)

;; Modifies existing entry attributes
(define-public (modify-entry-attributes (eid uint) (updated-name (string-ascii 64)) (updated-magnitude uint) 
                                        (updated-sector (string-ascii 32)) (updated-summary (string-ascii 128)) 
                                        (updated-markers (list 10 (string-ascii 32))))
  (let
    (
      (entry-data (unwrap! (map-get? vault-entries { entry-id: eid }) ERR_ENTRY_NOT_FOUND))
    )
    (asserts! (entry-exists eid) ERR_ENTRY_NOT_FOUND)
    (asserts! (is-eq (get keeper-addr entry-data) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (> (len updated-name) u0) ERR_NAME_INVALID)
    (asserts! (< (len updated-name) u65) ERR_NAME_INVALID)
    (asserts! (> updated-magnitude u0) ERR_MAGNITUDE_OUT_OF_RANGE)
    (asserts! (< updated-magnitude u1000000000) ERR_MAGNITUDE_OUT_OF_RANGE)
    (asserts! (> (len updated-sector) u0) ERR_SECTOR_MALFORMED)
    (asserts! (< (len updated-sector) u33) ERR_SECTOR_MALFORMED)
    (asserts! (> (len updated-summary) u0) ERR_NAME_INVALID)
    (asserts! (< (len updated-summary) u129) ERR_NAME_INVALID)
    (asserts! (validate-marker-collection updated-markers) ERR_NAME_INVALID)

    (map-set vault-entries
      { entry-id: eid }
      (merge entry-data { 
        entry-name: updated-name, 
        magnitude-val: updated-magnitude, 
        sector-identifier: updated-sector, 
        summary-text: updated-summary, 
        marker-list: updated-markers 
      })
    )
    (ok true)
  )
)

;; Assigns keeper role to different address
(define-public (reassign-keeper (eid uint) (incoming-keeper principal))
  (let
    (
      (entry-data (unwrap! (map-get? vault-entries { entry-id: eid }) ERR_ENTRY_NOT_FOUND))
    )
    (asserts! (entry-exists eid) ERR_ENTRY_NOT_FOUND)
    (asserts! (is-entry-keeper eid tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (not (is-eq incoming-keeper tx-sender)) ERR_VALIDATION_FAILED)
    (asserts! (is-address-valid incoming-keeper) ERR_ADDRESS_MALFORMED)

    (map-set vault-entries
      { entry-id: eid }
      (merge entry-data { keeper-addr: incoming-keeper })
    )
    (map-set access-grants
      { entry-id: eid, grantee-addr: incoming-keeper }
      {
        access-enabled: true,
        issuer-addr: tx-sender,
        issued-at-height: block-height
      }
    )
    (ok true)
  )
)

;; Enables viewing access for specified address
(define-public (enable-access (eid uint) (beneficiary-addr principal))
  (let
    (
      (entry-data (unwrap! (map-get? vault-entries { entry-id: eid }) ERR_ENTRY_NOT_FOUND))
    )
    (asserts! (entry-exists eid) ERR_ENTRY_NOT_FOUND)
    (asserts! (is-entry-keeper eid tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (not (is-eq beneficiary-addr tx-sender)) ERR_VALIDATION_FAILED)

    (map-set access-grants
      { entry-id: eid, grantee-addr: beneficiary-addr }
      { 
        access-enabled: true,
        issuer-addr: tx-sender,
        issued-at-height: block-height
      }
    )
    (ok true)
  )
)

;; Disables viewing access and removes subscription
(define-public (disable-access (eid uint) (target-addr principal))
  (let
    (
      (entry-data (unwrap! (map-get? vault-entries { entry-id: eid }) ERR_ENTRY_NOT_FOUND))
      (grant-data (unwrap! (map-get? access-grants { entry-id: eid, grantee-addr: target-addr }) ERR_NOT_AUTHORIZED))
    )
    (asserts! (entry-exists eid) ERR_ENTRY_NOT_FOUND)
    (asserts! (is-entry-keeper eid tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (not (is-eq target-addr tx-sender)) ERR_VALIDATION_FAILED)

    (map-delete access-grants { entry-id: eid, grantee-addr: target-addr })
    (if (is-subscribed eid target-addr)
      (map-delete observer-subscriptions { observer-addr: target-addr, target-entry: eid })
      true
    )
    (ok true)
  )
)

;; Adds entry to observer subscription list
(define-public (subscribe-to-entry (eid uint))
  (let
    (
      (entry-data (unwrap! (map-get? vault-entries { entry-id: eid }) ERR_ENTRY_NOT_FOUND))
    )
    (asserts! (entry-exists eid) ERR_ENTRY_NOT_FOUND)
    (asserts! (can-view-entry eid tx-sender) ERR_ACCESS_DENIED)
    (asserts! (not (is-subscribed eid tx-sender)) ERR_ALREADY_SUBSCRIBED)

    (map-insert observer-subscriptions
      { observer-addr: tx-sender, target-entry: eid }
      {
        subscription-start: block-height,
        subscription-refresh: block-height
      }
    )
    (ok true)
  )
)

;; Retrieves access status for given address
(define-read-only (check-access-status (eid uint) (query-addr principal))
  (ok (can-view-entry eid query-addr))
)

;; Validates entry data structure and constraints
(define-public (verify-entry-integrity (eid uint))
  (let
    (
      (entry-data (unwrap! (map-get? vault-entries { entry-id: eid }) ERR_ENTRY_NOT_FOUND))
      (keeper-grant (map-get? access-grants { entry-id: eid, grantee-addr: (get keeper-addr entry-data) }))
    )
    (asserts! (entry-exists eid) ERR_ENTRY_NOT_FOUND)
    (asserts! (is-entry-keeper eid tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-some keeper-grant) ERR_ACCESS_DENIED)
    (asserts! (and (> (len (get entry-name entry-data)) u0) (< (len (get entry-name entry-data)) u65)) ERR_NAME_INVALID)
    (asserts! (and (> (get magnitude-val entry-data) u0) (< (get magnitude-val entry-data) u1000000000)) ERR_MAGNITUDE_OUT_OF_RANGE)
    (asserts! (and (> (len (get sector-identifier entry-data)) u0) (< (len (get sector-identifier entry-data)) u33)) ERR_SECTOR_MALFORMED)
    (asserts! (and (> (len (get summary-text entry-data)) u0) (< (len (get summary-text entry-data)) u129)) ERR_NAME_INVALID)
    (asserts! (validate-marker-collection (get marker-list entry-data)) ERR_NAME_INVALID)
    (ok true)
  )
)

;; Processes authentication token for secured operations
(define-public (process-auth-token (eid uint) (token-val uint) (operation-tag (string-ascii 32)))
  (let
    (
      (entry-data (unwrap! (map-get? vault-entries { entry-id: eid }) ERR_ENTRY_NOT_FOUND))
      (grant-data (unwrap! (map-get? access-grants { entry-id: eid, grantee-addr: tx-sender }) ERR_ACCESS_DENIED))
      (computed-hash (+ eid block-height (get magnitude-val entry-data)))
    )
    (asserts! (entry-exists eid) ERR_ENTRY_NOT_FOUND)
    (asserts! (can-view-entry eid tx-sender) ERR_ACCESS_DENIED)
    (asserts! (> (len operation-tag) u0) ERR_NAME_INVALID)
    (asserts! (< (len operation-tag) u33) ERR_NAME_INVALID)
    (asserts! (> token-val u0) ERR_VALIDATION_FAILED)
    (asserts! (is-eq (mod computed-hash u1000) (mod token-val u1000)) ERR_VALIDATION_FAILED)

    (map-set access-grants
      { entry-id: eid, grantee-addr: tx-sender }
      (merge grant-data { issued-at-height: block-height })
    )
    (ok computed-hash)
  )
)

;; Records activity log for entry operations
(define-public (log-entry-activity (eid uint) (activity-type (string-ascii 32)) (activity-details (string-ascii 96)))
  (let
    (
      (entry-data (unwrap! (map-get? vault-entries { entry-id: eid }) ERR_ENTRY_NOT_FOUND))
    )
    (asserts! (entry-exists eid) ERR_ENTRY_NOT_FOUND)
    (asserts! (can-view-entry eid tx-sender) ERR_ACCESS_DENIED)
    (asserts! (> (len activity-type) u0) ERR_NAME_INVALID)
    (asserts! (< (len activity-type) u33) ERR_NAME_INVALID)
    (asserts! (> (len activity-details) u0) ERR_NAME_INVALID)
    (asserts! (< (len activity-details) u97) ERR_NAME_INVALID)

    (map-set access-grants
      { entry-id: eid, grantee-addr: tx-sender }
      { 
        access-enabled: true,
        issuer-addr: tx-sender,
        issued-at-height: block-height
      }
    )
    (ok block-height)
  )
)

;; Administrative override for keeper reassignment
(define-public (operator-force-reassign (eid uint) (replacement-keeper principal) (justification (string-ascii 64)))
  (let
    (
      (entry-data (unwrap! (map-get? vault-entries { entry-id: eid }) ERR_ENTRY_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender VAULT_OPERATOR) ERR_NOT_AUTHORIZED)
    (asserts! (entry-exists eid) ERR_ENTRY_NOT_FOUND)
    (asserts! (is-address-valid replacement-keeper) ERR_ADDRESS_MALFORMED)
    (asserts! (> (len justification) u0) ERR_NAME_INVALID)
    (asserts! (< (len justification) u65) ERR_NAME_INVALID)
    (asserts! (not (is-eq replacement-keeper (get keeper-addr entry-data))) ERR_VALIDATION_FAILED)

    (map-set vault-entries
      { entry-id: eid }
      (merge entry-data { keeper-addr: replacement-keeper })
    )
    (map-set access-grants
      { entry-id: eid, grantee-addr: replacement-keeper }
      {
        access-enabled: true,
        issuer-addr: VAULT_OPERATOR,
        issued-at-height: block-height
      }
    )
    (ok true)
  )
)

