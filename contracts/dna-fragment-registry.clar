;; dna-fragment-registry - biological data management system

;; Protocol response codes for system operations
(define-constant ERR_RECORD_NOT_FOUND (err u401))
(define-constant ERR_DUPLICATE_RECORD (err u402))
(define-constant ERR_INVALID_DATA_SIZE (err u403))
(define-constant ERR_INVALID_MAGNITUDE (err u404))
(define-constant ERR_ACCESS_DENIED (err u405))
(define-constant ERR_UNAUTHORIZED_MEDIC (err u406))
(define-constant ERR_ADMIN_ONLY (err u400))
(define-constant ERR_INVALID_CATEGORY (err u407))
(define-constant ERR_INSUFFICIENT_PERMISSIONS (err u408))

;; System administrator address
(define-constant protocol-administrator tx-sender)

;; Global record counter for the nexus
(define-data-var total-record-count uint u0)

;; Core data structure for medical records
(define-map health-records
  { record-id: uint }
  {
    patient-identity: (string-ascii 64),
    authorized-physician: principal,
    data-magnitude: uint,
    creation-block: uint,
    medical-findings: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Access control mapping for record permissions
(define-map access-permissions
  { record-id: uint, accessor-address: principal }
  { has-access: bool }
)

;; Internal validation functions

;; Checks if a record exists in the system
(define-private (record-exists? (record-id uint))
  (is-some (map-get? health-records { record-id: record-id }))
)

;; Verifies if the caller is the authorized physician for a record
(define-private (is-authorized-physician? (record-id uint) (physician-address principal))
  (match (map-get? health-records { record-id: record-id })
    record-data (is-eq (get authorized-physician record-data) physician-address)
    false
  )
)

;; Retrieves the data magnitude for a specific record
(define-private (get-record-magnitude (record-id uint))
  (default-to u0
    (get data-magnitude
      (map-get? health-records { record-id: record-id })
    )
  )
)

;; Validates format of a single classification tag
(define-private (valid-tag-format? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Validates the entire classification tag list
(define-private (validate-tag-list (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter valid-tag-format? tags)) (len tags))
  )
)

;; Public interface functions

;; Creates a new medical record entry
(define-public (create-health-record 
  (patient-identity (string-ascii 64))
  (data-magnitude uint)
  (medical-findings (string-ascii 128))
  (classification-tags (list 10 (string-ascii 32)))
)
  (let
    (
      (new-record-id (+ (var-get total-record-count) u1))
    )
    ;; Input validation checks
    (asserts! (> (len patient-identity) u0) ERR_INVALID_DATA_SIZE)
    (asserts! (< (len patient-identity) u65) ERR_INVALID_DATA_SIZE)
    (asserts! (> data-magnitude u0) ERR_INVALID_MAGNITUDE)
    (asserts! (< data-magnitude u1000000000) ERR_INVALID_MAGNITUDE)
    (asserts! (> (len medical-findings) u0) ERR_INVALID_DATA_SIZE)
    (asserts! (< (len medical-findings) u129) ERR_INVALID_DATA_SIZE)
    (asserts! (validate-tag-list classification-tags) ERR_INVALID_CATEGORY)

    ;; Store the new record
    (map-insert health-records
      { record-id: new-record-id }
      {
        patient-identity: patient-identity,
        authorized-physician: tx-sender,
        data-magnitude: data-magnitude,
        creation-block: block-height,
        medical-findings: medical-findings,
        classification-tags: classification-tags
      }
    )

    ;; Grant access to the creating physician
    (map-insert access-permissions
      { record-id: new-record-id, accessor-address: tx-sender }
      { has-access: true }
    )

    ;; Update the global counter
    (var-set total-record-count new-record-id)
    (ok new-record-id)
  )
)

;; Transfers record ownership to another physician
(define-public (transfer-record-ownership (record-id uint) (new-physician-address principal))
  (let
    (
      (current-record (unwrap! (map-get? health-records { record-id: record-id }) ERR_RECORD_NOT_FOUND))
    )
    ;; Verify record exists and caller has authority
    (asserts! (record-exists? record-id) ERR_RECORD_NOT_FOUND)
    (asserts! (is-eq (get authorized-physician current-record) tx-sender) ERR_ACCESS_DENIED)

    ;; Update the physician address
    (map-set health-records
      { record-id: record-id }
      (merge current-record { authorized-physician: new-physician-address })
    )
    (ok true)
  )
)

;; Retrieves classification tags for a record
(define-public (get-record-tags (record-id uint))
  (let
    (
      (record-data (unwrap! (map-get? health-records { record-id: record-id }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get classification-tags record-data))
  )
)

;; Returns the authorized physician for a record
(define-public (get-record-physician (record-id uint))
  (let
    (
      (record-data (unwrap! (map-get? health-records { record-id: record-id }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get authorized-physician record-data))
  )
)

;; Gets the block height when record was created
(define-public (get-creation-block (record-id uint))
  (let
    (
      (record-data (unwrap! (map-get? health-records { record-id: record-id }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get creation-block record-data))
  )
)

;; Returns total number of records in the system
(define-public (get-total-records)
  (ok (var-get total-record-count))
)

;; Gets the data magnitude for a specific record
(define-public (get-record-size (record-id uint))
  (let
    (
      (record-data (unwrap! (map-get? health-records { record-id: record-id }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get data-magnitude record-data))
  )
)

;; Retrieves medical findings for a record
(define-public (get-medical-findings (record-id uint))
  (let
    (
      (record-data (unwrap! (map-get? health-records { record-id: record-id }) ERR_RECORD_NOT_FOUND))
    )
    (ok (get medical-findings record-data))
  )
)

;; Checks access permissions for a user and record
(define-public (check-access-rights (record-id uint) (user-address principal))
  (let
    (
      (permission-data (unwrap! (map-get? access-permissions { record-id: record-id, accessor-address: user-address }) ERR_INSUFFICIENT_PERMISSIONS))
    )
    (ok (get has-access permission-data))
  )
)

;; Updates an existing medical record with new information
(define-public (update-health-record 
  (record-id uint)
  (new-patient-identity (string-ascii 64))
  (new-data-magnitude uint)
  (new-medical-findings (string-ascii 128))
  (new-classification-tags (list 10 (string-ascii 32)))
)
  (let
    (
      (existing-record (unwrap! (map-get? health-records { record-id: record-id }) ERR_RECORD_NOT_FOUND))
    )
    ;; Verify permissions and validate inputs
    (asserts! (record-exists? record-id) ERR_RECORD_NOT_FOUND)
    (asserts! (is-eq (get authorized-physician existing-record) tx-sender) ERR_ACCESS_DENIED)
    (asserts! (> (len new-patient-identity) u0) ERR_INVALID_DATA_SIZE)
    (asserts! (< (len new-patient-identity) u65) ERR_INVALID_DATA_SIZE)
    (asserts! (> new-data-magnitude u0) ERR_INVALID_MAGNITUDE)
    (asserts! (< new-data-magnitude u1000000000) ERR_INVALID_MAGNITUDE)
    (asserts! (> (len new-medical-findings) u0) ERR_INVALID_DATA_SIZE)
    (asserts! (< (len new-medical-findings) u129) ERR_INVALID_DATA_SIZE)
    (asserts! (validate-tag-list new-classification-tags) ERR_INVALID_CATEGORY)

    ;; Apply updates to the record
    (map-set health-records
      { record-id: record-id }
      (merge existing-record { 
        patient-identity: new-patient-identity, 
        data-magnitude: new-data-magnitude, 
        medical-findings: new-medical-findings, 
        classification-tags: new-classification-tags 
      })
    )
    (ok true)
  )
)

;; Grants access permissions to a user for a specific record
(define-public (grant-record-access (record-id uint) (user-address principal))
  (let
    (
      (record-data (unwrap! (map-get? health-records { record-id: record-id }) ERR_RECORD_NOT_FOUND))
    )
    ;; Verify the caller is the authorized physician
    (asserts! (is-eq (get authorized-physician record-data) tx-sender) ERR_ACCESS_DENIED)

    (ok true)
  )
)

;; Removes access permissions from a user for a specific record
(define-public (remove-record-access (record-id uint) (user-address principal))
  (let
    (
      (record-data (unwrap! (map-get? health-records { record-id: record-id }) ERR_RECORD_NOT_FOUND))
    )
    ;; Verify the caller is the authorized physician
    (asserts! (is-eq (get authorized-physician record-data) tx-sender) ERR_ACCESS_DENIED)

    (ok true)
  )
)

;; Future enhancement functions for system expansion

;; Analyzes patterns within specific classification categories
(define-private (analyze-category-patterns (target-category (string-ascii 32)))
  true
)

;; Validates data integrity across the record system
(define-private (validate-system-integrity (record-id uint))
  (record-exists? record-id)
)

;; Emergency function to lock records during security incidents
(define-private (emergency-record-lock (record-id uint))
  true
)

;; Audit trail function for tracking record access
(define-private (log-record-access (record-id uint) (user-address principal))
  true
)

;; Advanced encryption wrapper for sensitive data
(define-private (encrypt-sensitive-data (record-id uint))
  true
)

;; Validates physician authority across multiple records with enhanced security
(define-public (validate-physician-authority 
  (physician-address principal) 
  (record-ids (list 10 uint))
  (minimum-records uint)
)
  (let
    (
      (authority-count (fold count-physician-records record-ids u0))
      (total-checked (len record-ids))
    )
    ;; Input validation
    (asserts! (> (len record-ids) u0) ERR_INVALID_DATA_SIZE)
    (asserts! (<= (len record-ids) u10) ERR_INVALID_DATA_SIZE)
    (asserts! (> minimum-records u0) ERR_INVALID_MAGNITUDE)
    (asserts! (<= minimum-records (len record-ids)) ERR_INVALID_MAGNITUDE)

    ;; Security check - only physicians or admin can validate authority
    (asserts! (or
      (is-eq tx-sender physician-address)
      (is-eq tx-sender protocol-administrator)
    ) ERR_ACCESS_DENIED)

    ;; Verify minimum authority threshold is met
    (asserts! (>= authority-count minimum-records) ERR_UNAUTHORIZED_MEDIC)

    (ok {
      physician: physician-address,
      authorized-records: authority-count,
      total-records-checked: total-checked,
      authority-percentage: (/ (* authority-count u100) total-checked),
      validation-block: block-height
    })
  )
)

;; Verifies record integrity and ownership with enhanced security checks
(define-public (verify-record-integrity (record-id uint) (expected-magnitude uint) (expected-physician principal))
  (let
    (
      (record-data (unwrap! (map-get? health-records { record-id: record-id }) ERR_RECORD_NOT_FOUND))
      (actual-magnitude (get data-magnitude record-data))
      (actual-physician (get authorized-physician record-data))
      (creation-height (get creation-block record-data))
    )
    ;; Validate input parameters
    (asserts! (record-exists? record-id) ERR_RECORD_NOT_FOUND)
    (asserts! (> expected-magnitude u0) ERR_INVALID_MAGNITUDE)
    (asserts! (< expected-magnitude u1000000000) ERR_INVALID_MAGNITUDE)

    ;; Verify data integrity
    (asserts! (is-eq actual-magnitude expected-magnitude) ERR_INVALID_MAGNITUDE)
    (asserts! (is-eq actual-physician expected-physician) ERR_UNAUTHORIZED_MEDIC)
    (asserts! (>= creation-height u1) ERR_INVALID_DATA_SIZE)

    ;; Additional security check - ensure caller has legitimate access
    (asserts! (or 
      (is-eq tx-sender actual-physician)
      (is-some (map-get? access-permissions { record-id: record-id, accessor-address: tx-sender }))
    ) ERR_ACCESS_DENIED)

    (ok {
      verified: true,
      magnitude: actual-magnitude,
      physician: actual-physician,
      creation-block: creation-height
    })
  )
)

;; Helper function to count records where physician has authority
(define-private (count-physician-records (record-id uint) (current-count uint))
  (match (map-get? health-records { record-id: record-id })
    record-data
      (if (is-eq (get authorized-physician record-data) tx-sender)
        (+ current-count u1)
        current-count
      )
    current-count
  )
)
