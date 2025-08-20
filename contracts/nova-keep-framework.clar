;; NovaKeep-Framework
;; Built for secure handling of digital collectibles and their provenance tracking

;; =========================================================
;; System Constants: Transaction Response Codes
;; =========================================================

;; Administrative operation response codes
(define-constant response-unauthorized-operation (err u400))
(define-constant response-record-missing (err u401))
(define-constant response-entry-already-exists (err u402))
(define-constant response-invalid-record-name (err u403))
(define-constant response-size-validation-failed (err u404))
(define-constant response-permission-denied (err u405))
(define-constant response-operation-blocked (err u406))
(define-constant response-viewing-restricted (err u407))
(define-constant response-category-validation-error (err u408))

;; =========================================================
;; State Management: Core System Variables  
;; =========================================================

;; Counter for tracking total registered items in the system
(define-data-var global-item-counter uint u0)

;; System administrator role assigned to contract deployer
(define-constant system-administrator tx-sender)

;; =========================================================
;; Data Storage: Primary System Maps
;; =========================================================

;; Authentication specialist registry for verification purposes
(define-map specialist-registry
  { specialist: principal }
  { is-active: bool }
)

;; Main storage for all registered digital items
(define-map digital-item-vault
  { item-identifier: uint }
  {
    item-name: (string-ascii 64),
    current-owner: principal,
    item-dimensions: uint,
    creation-block: uint,
    item-summary: (string-ascii 128),
    category-tags: (list 10 (string-ascii 32))
  }
)

;; Verification records maintained by qualified specialists
(define-map verification-records
  { item-identifier: uint }
  {
    verification-status: bool,
    verifying-specialist: principal,
    verification-block: uint,
    specialist-commentary: (string-ascii 256)
  }
)

;; Access control system for item viewing privileges
(define-map viewing-privileges
  { item-identifier: uint, accessor: principal }
  { access-allowed: bool }
)

;; =========================================================
;; Helper Functions: Internal Validation Logic
;; =========================================================

;; Determine if a digital item record exists in the vault
(define-private (does-item-exist (item-identifier uint))
  (is-some (map-get? digital-item-vault { item-identifier: item-identifier }))
)

;; Confirm ownership rights for a specific digital item
(define-private (confirm-item-ownership (item-identifier uint) (potential-owner principal))
  (match (map-get? digital-item-vault { item-identifier: item-identifier })
    item-record (is-eq (get current-owner item-record) potential-owner)
    false
  )
)

;; Calculate stored dimensions for a registered item
(define-private (get-item-dimensions (item-identifier uint))
  (default-to u0
    (get item-dimensions
      (map-get? digital-item-vault { item-identifier: item-identifier })
    )
  )
)

;; Validate individual category tag format and length
(define-private (is-valid-category-tag (category-tag (string-ascii 32)))
  (and
    (> (len category-tag) u0)
    (< (len category-tag) u33)
  )
)

;; Ensure all category tags meet system requirements
(define-private (validate-all-category-tags (category-tags (list 10 (string-ascii 32))))
  (and
    (> (len category-tags) u0)
    (<= (len category-tags) u10)
    (is-eq (len (filter is-valid-category-tag category-tags)) (len category-tags))
  )
)

;; =========================================================
;; Core Operations: Digital Item Registration
;; =========================================================

;; Create and register a new digital item in the vault system
(define-public (create-digital-record 
                (record-name (string-ascii 64)) 
                (item-size uint) 
                (record-summary (string-ascii 128)) 
                (item-categories (list 10 (string-ascii 32))))
  (let
    (
      (new-record-id (+ (var-get global-item-counter) u1))
    )
    ;; Input parameter validation checks
    (asserts! (> (len record-name) u0) response-invalid-record-name)
    (asserts! (< (len record-name) u65) response-invalid-record-name)
    (asserts! (> item-size u0) response-size-validation-failed)
    (asserts! (< item-size u1000000000) response-size-validation-failed)
    (asserts! (> (len record-summary) u0) response-invalid-record-name)
    (asserts! (< (len record-summary) u129) response-invalid-record-name)
    (asserts! (validate-all-category-tags item-categories) response-category-validation-error)

    ;; Insert new digital item record into vault
    (map-insert digital-item-vault
      { item-identifier: new-record-id }
      {
        item-name: record-name,
        current-owner: tx-sender,
        item-dimensions: item-size,
        creation-block: block-height,
        item-summary: record-summary,
        category-tags: item-categories
      }
    )

    ;; Automatically grant viewing access to item creator
    (map-insert viewing-privileges
      { item-identifier: new-record-id, accessor: tx-sender }
      { access-allowed: true }
    )

    ;; Increment global counter for tracking purposes
    (var-set global-item-counter new-record-id)

    ;; Return successfully created item identifier
    (ok new-record-id)
  )
)

;; =========================================================
;; Item Management: Modification and Transfer Operations
;; =========================================================

;; Remove a digital item permanently from the vault system
(define-public (remove-digital-record (item-identifier uint))
  (let
    (
      (current-record (unwrap! (map-get? digital-item-vault { item-identifier: item-identifier }) response-record-missing))
    )
    ;; Verify item exists and ownership permissions
    (asserts! (does-item-exist item-identifier) response-record-missing)
    (asserts! (is-eq (get current-owner current-record) tx-sender) response-operation-blocked)

    ;; Execute permanent removal from vault
    (map-delete digital-item-vault { item-identifier: item-identifier })

    (ok true)
  )
)

;; Update existing digital item information and metadata
(define-public (modify-record-information 
                (item-identifier uint) 
                (updated-name (string-ascii 64)) 
                (updated-size uint) 
                (updated-summary (string-ascii 128)) 
                (updated-categories (list 10 (string-ascii 32))))
  (let
    (
      (current-record (unwrap! (map-get? digital-item-vault { item-identifier: item-identifier }) response-record-missing))
    )
    ;; Verify item existence and ownership authorization
    (asserts! (does-item-exist item-identifier) response-record-missing)
    (asserts! (is-eq (get current-owner current-record) tx-sender) response-operation-blocked)

    ;; Validate all updated information meets requirements
    (asserts! (> (len updated-name) u0) response-invalid-record-name)
    (asserts! (< (len updated-name) u65) response-invalid-record-name)
    (asserts! (> updated-size u0) response-size-validation-failed)
    (asserts! (< updated-size u1000000000) response-size-validation-failed)
    (asserts! (> (len updated-summary) u0) response-invalid-record-name)
    (asserts! (< (len updated-summary) u129) response-invalid-record-name)
    (asserts! (validate-all-category-tags updated-categories) response-category-validation-error)

    ;; Apply updates to existing record while preserving other data
    (map-set digital-item-vault
      { item-identifier: item-identifier }
      (merge current-record { 
        item-name: updated-name, 
        item-dimensions: updated-size, 
        item-summary: updated-summary, 
        category-tags: updated-categories 
      })
    )

    (ok true)
  )
)

;; Transfer ownership rights to a different principal
(define-public (change-item-ownership (item-identifier uint) (recipient-owner principal))
  (let
    (
      (current-record (unwrap! (map-get? digital-item-vault { item-identifier: item-identifier }) response-record-missing))
    )
    ;; Confirm item exists and caller has ownership rights
    (asserts! (does-item-exist item-identifier) response-record-missing)
    (asserts! (is-eq (get current-owner current-record) tx-sender) response-operation-blocked)

    ;; Execute ownership transfer to new principal
    (map-set digital-item-vault
      { item-identifier: item-identifier }
      (merge current-record { current-owner: recipient-owner })
    )

    (ok true)
  )
)

;; =========================================================
;; Access Control: Permission Management System
;; =========================================================

;; Remove viewing access for a specific principal
(define-public (disable-item-access (item-identifier uint) (target-accessor principal))
  (let
    (
      (current-record (unwrap! (map-get? digital-item-vault { item-identifier: item-identifier }) response-record-missing))
    )
    ;; Verify item exists and caller has administrative rights
    (asserts! (does-item-exist item-identifier) response-record-missing)
    (asserts! (is-eq (get current-owner current-record) tx-sender) response-operation-blocked)
    (asserts! (not (is-eq target-accessor tx-sender)) response-invalid-record-name) ;; Owner cannot remove own access

    ;; Remove access privileges for target principal
    (map-delete viewing-privileges { item-identifier: item-identifier, accessor: target-accessor })

    (ok true)
  )
)

;; Retrieve digital item information if authorized
(define-public (access-item-information (item-identifier uint))
  (let
    (
      (current-record (unwrap! (map-get? digital-item-vault { item-identifier: item-identifier }) response-record-missing))
      (access-permission (map-get? viewing-privileges { item-identifier: item-identifier, accessor: tx-sender }))
    )
    ;; Check for item existence in vault
    (asserts! (does-item-exist item-identifier) response-record-missing)

    ;; Validate viewing authorization
    (asserts! (or 
                (is-eq (get current-owner current-record) tx-sender)
                (is-some access-permission)
                (and (is-some access-permission) (get access-allowed (unwrap! access-permission response-viewing-restricted)))
              ) 
              response-viewing-restricted)

    ;; Return item information if properly authorized
    (ok current-record)
  )
)

;; =========================================================
;; Verification System: Specialist Authentication
;; =========================================================

;; Perform verification process for registered digital items
(define-public (verify-digital-item (item-identifier uint) (verification-notes (string-ascii 256)))
  (let
    (
      (current-record (unwrap! (map-get? digital-item-vault { item-identifier: item-identifier }) response-record-missing))
      (specialist-status (unwrap! (map-get? specialist-registry { specialist: tx-sender }) response-operation-blocked))
    )
    ;; Confirm item exists in the vault system
    (asserts! (does-item-exist item-identifier) response-record-missing)

    ;; Verify specialist credentials and active status
    (asserts! (get is-active specialist-status) response-operation-blocked)

    (ok true)
  )
)

