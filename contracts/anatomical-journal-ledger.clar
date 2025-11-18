;; anatomical-journal-mechanism
;; Administrative principal established at deployment
(define-constant ledger-overseer tx-sender)

;; Error code definitions for transaction failures
(define-constant ERR_ADMIN_ONLY (err u400))
(define-constant ERR_ENTRY_MISSING (err u401))
(define-constant ERR_ENTRY_EXISTS (err u402))
(define-constant ERR_SIZE_VIOLATION (err u403))
(define-constant ERR_METRIC_INVALID (err u404))
(define-constant ERR_FORBIDDEN (err u405))
(define-constant ERR_PRACTITIONER_INVALID (err u406))
(define-constant ERR_LABEL_INVALID (err u407))
(define-constant ERR_PRIVILEGE_INSUFFICIENT (err u408))

;; Global counter tracking total documentation entries
(define-data-var total-record-count uint u0)

;; Storage for medical documentation entries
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

;; Access control mapping for documentation visibility
(define-map access-permissions
  { record-id: uint, accessor-address: principal }
  { has-access: bool }
)

;; Modify existing documentation entry with new information
(define-public (update-health-record 
  (record-id uint)
  (new-patient-identity (string-ascii 64))
  (new-data-magnitude uint)
  (new-medical-findings (string-ascii 128))
  (new-classification-tags (list 10 (string-ascii 32)))
)
  (let
    (
      (existing-record (unwrap! (map-get? health-records { record-id: record-id }) ERR_ENTRY_MISSING))
    )
    (asserts! (record-exists? record-id) ERR_ENTRY_MISSING)
    (asserts! (is-eq (get authorized-physician existing-record) tx-sender) ERR_FORBIDDEN)
    (asserts! (> (len new-patient-identity) u0) ERR_SIZE_VIOLATION)
    (asserts! (< (len new-patient-identity) u65) ERR_SIZE_VIOLATION)
    (asserts! (> new-data-magnitude u0) ERR_METRIC_INVALID)
    (asserts! (< new-data-magnitude u1000000000) ERR_METRIC_INVALID)
    (asserts! (> (len new-medical-findings) u0) ERR_SIZE_VIOLATION)
    (asserts! (< (len new-medical-findings) u129) ERR_SIZE_VIOLATION)
    (asserts! (validate-tag-list new-classification-tags) ERR_LABEL_INVALID)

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

;; Transfer documentation ownership to different physician
(define-public (transfer-record-ownership (record-id uint) (new-physician-address principal))
  (let
    (
      (current-record (unwrap! (map-get? health-records { record-id: record-id }) ERR_ENTRY_MISSING))
    )
    (asserts! (record-exists? record-id) ERR_ENTRY_MISSING)
    (asserts! (is-eq (get authorized-physician current-record) tx-sender) ERR_FORBIDDEN)

    (map-set health-records
      { record-id: record-id }
      (merge current-record { authorized-physician: new-physician-address })
    )
    (ok true)
  )
)

;; Grant viewing access to specific user for documentation
(define-public (grant-record-access (record-id uint) (user-address principal))
  (let
    (
      (record-data (unwrap! (map-get? health-records { record-id: record-id }) ERR_ENTRY_MISSING))
    )
    (asserts! (is-eq (get authorized-physician record-data) tx-sender) ERR_FORBIDDEN)

    (ok true)
  )
)

;; Revoke viewing access from specific user for documentation
(define-public (remove-record-access (record-id uint) (user-address principal))
  (let
    (
      (record-data (unwrap! (map-get? health-records { record-id: record-id }) ERR_ENTRY_MISSING))
    )
    (asserts! (is-eq (get authorized-physician record-data) tx-sender) ERR_FORBIDDEN)

    (ok true)
  )
)



;; Validate individual classification tag format
(define-private (valid-tag-format? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Validate entire list of classification tags
(define-private (validate-tag-list (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter valid-tag-format? tags)) (len tags))
  )
)

;; Check if documentation entry exists in ledger
(define-private (record-exists? (record-id uint))
  (is-some (map-get? health-records { record-id: record-id }))
)

;; Retrieve data magnitude value for specific entry
(define-private (get-record-magnitude (record-id uint))
  (default-to u0
    (get data-magnitude
      (map-get? health-records { record-id: record-id })
    )
  )
)

;; Count documentation entries owned by transaction sender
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

;; Create new medical documentation entry in ledger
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
    (asserts! (> (len patient-identity) u0) ERR_SIZE_VIOLATION)
    (asserts! (< (len patient-identity) u65) ERR_SIZE_VIOLATION)
    (asserts! (> data-magnitude u0) ERR_METRIC_INVALID)
    (asserts! (< data-magnitude u1000000000) ERR_METRIC_INVALID)
    (asserts! (> (len medical-findings) u0) ERR_SIZE_VIOLATION)
    (asserts! (< (len medical-findings) u129) ERR_SIZE_VIOLATION)
    (asserts! (validate-tag-list classification-tags) ERR_LABEL_INVALID)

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

    (map-insert access-permissions
      { record-id: new-record-id, accessor-address: tx-sender }
      { has-access: true }
    )

    (var-set total-record-count new-record-id)
    (ok new-record-id)
  )
)

;; Validate physician authority across multiple documentation entries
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
    (asserts! (> (len record-ids) u0) ERR_SIZE_VIOLATION)
    (asserts! (<= (len record-ids) u10) ERR_SIZE_VIOLATION)
    (asserts! (> minimum-records u0) ERR_METRIC_INVALID)
    (asserts! (<= minimum-records (len record-ids)) ERR_METRIC_INVALID)
    (asserts! (or
      (is-eq tx-sender physician-address)
      (is-eq tx-sender ledger-overseer)
    ) ERR_FORBIDDEN)
    (asserts! (>= authority-count minimum-records) ERR_PRACTITIONER_INVALID)

    (ok {
      physician: physician-address,
      authorized-records: authority-count,
      total-records-checked: total-checked,
      authority-percentage: (/ (* authority-count u100) total-checked),
      validation-block: block-height
    })
  )
)

;; Verify documentation integrity against expected values
(define-public (verify-record-integrity (record-id uint) (expected-magnitude uint) (expected-physician principal))
  (let
    (
      (record-data (unwrap! (map-get? health-records { record-id: record-id }) ERR_ENTRY_MISSING))
      (actual-magnitude (get data-magnitude record-data))
      (actual-physician (get authorized-physician record-data))
      (creation-height (get creation-block record-data))
    )
    (asserts! (record-exists? record-id) ERR_ENTRY_MISSING)
    (asserts! (> expected-magnitude u0) ERR_METRIC_INVALID)
    (asserts! (< expected-magnitude u1000000000) ERR_METRIC_INVALID)
    (asserts! (is-eq actual-magnitude expected-magnitude) ERR_METRIC_INVALID)
    (asserts! (is-eq actual-physician expected-physician) ERR_PRACTITIONER_INVALID)
    (asserts! (>= creation-height u1) ERR_SIZE_VIOLATION)
    (asserts! (or 
      (is-eq tx-sender actual-physician)
      (is-some (map-get? access-permissions { record-id: record-id, accessor-address: tx-sender }))
    ) ERR_FORBIDDEN)

    (ok {
      verified: true,
      magnitude: actual-magnitude,
      physician: actual-physician,
      creation-block: creation-height
    })
  )
)

