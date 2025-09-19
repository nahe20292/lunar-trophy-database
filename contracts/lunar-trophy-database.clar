;; lunar-trophy-database - digital asset management system for unique collectible items
;; Implements secure ownership tracking, metadata validation, and controlled access mechanisms
;; Supports comprehensive item classification and stakeholder permission management

;; -----------------------------
;; System Configuration Constants
;; -----------------------------

;; Protocol authority designation
(define-constant VAULT-SUPREME-AUTHORITY tx-sender)

;; System response codes for error handling
(define-constant ERR-ASSET-NOT-FOUND (err u401))
(define-constant ERR-DUPLICATE-ASSET-REGISTRATION (err u402))
(define-constant ERR-INSUFFICIENT-AUTHORITY (err u403))
(define-constant ERR-PERMISSION-DENIED (err u404))
(define-constant ERR-TITLE-FORMAT-VIOLATION (err u405))
(define-constant ERR-MEASUREMENT-OUT-OF-BOUNDS (err u406))
(define-constant ERR-IDENTITY-VERIFICATION-FAILED (err u407))
(define-constant ERR-TARGET-INVALID (err u408))

;; -----------------------------
;; Core Storage Infrastructure
;; -----------------------------

;; Global asset counter for unique identification
(define-data-var total-relic-count uint u0)

;; Primary asset registry with comprehensive metadata
(define-map quantum-relic-vault
  { asset-key: uint }
  {
    asset-title: (string-ascii 64),
    current-guardian: principal,
    physical-metrics: uint,
    creation-timestamp: uint,
    detailed-narrative: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Stakeholder access control matrix
(define-map guardian-access-matrix
  { asset-key: uint, guardian-identity: principal }
  { permission-status: bool }
)

;; -----------------------------
;; Internal Validation Logic
;; -----------------------------

;; Asset existence verification utility
(define-private (does-asset-exist-in-vault? (asset-key uint))
  (is-some (map-get? quantum-relic-vault { asset-key: asset-key }))
)

;; Guardian ownership validation mechanism
(define-private (confirm-guardian-ownership? (asset-key uint) (candidate-guardian principal))
  (match (map-get? quantum-relic-vault { asset-key: asset-key })
    vault-entry (is-eq (get current-guardian vault-entry) candidate-guardian)
    false
  )
)

;; Classification tag collection validator
(define-private (validate-tag-collection? (tag-set (list 10 (string-ascii 32))))
  (and
    (> (len tag-set) u0)
    (<= (len tag-set) u10)
    (is-eq (len (filter is-valid-classification-tag? tag-set)) (len tag-set))
  )
)

;; String length boundary checker
(define-private (check-string-constraints (input-string (string-ascii 64)) (min-len uint) (max-len uint))
  (and 
    (>= (len input-string) min-len)
    (<= (len input-string) max-len)
  )
)

;; Increment global asset counter
(define-private (advance-relic-counter)
  (let ((current-value (var-get total-relic-count)))
    (var-set total-relic-count (+ current-value u1))
    (ok current-value)
  )
)

;; Metric extraction utility
(define-private (get-asset-measurements (asset-key uint))
  (default-to u0 
    (get physical-metrics 
      (map-get? quantum-relic-vault { asset-key: asset-key })
    )
  )
)

;; Individual classification tag format validator
(define-private (is-valid-classification-tag? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; -----------------------------
;; External Interface Functions
;; -----------------------------

;; Asset registration endpoint
(define-public (inscribe-quantum-relic (asset-title (string-ascii 64)) (physical-metrics uint) (detailed-narrative (string-ascii 128)) (classification-tags (list 10 (string-ascii 32))))
  (let
    (
      (next-asset-id (+ (var-get total-relic-count) u1))
    )
    ;; Comprehensive input validation
    (asserts! (and (> (len asset-title) u0) (< (len asset-title) u65)) ERR-TITLE-FORMAT-VIOLATION)
    (asserts! (and (> physical-metrics u0) (< physical-metrics u1000000000)) ERR-MEASUREMENT-OUT-OF-BOUNDS)
    (asserts! (and (> (len detailed-narrative) u0) (< (len detailed-narrative) u129)) ERR-TITLE-FORMAT-VIOLATION)
    (asserts! (validate-tag-collection? classification-tags) ERR-TITLE-FORMAT-VIOLATION)

    ;; Create new vault entry
    (map-insert quantum-relic-vault
      { asset-key: next-asset-id }
      {
        asset-title: asset-title,
        current-guardian: tx-sender,
        physical-metrics: physical-metrics,
        creation-timestamp: block-height,
        detailed-narrative: detailed-narrative,
        classification-tags: classification-tags
      }
    )

    ;; Establish guardian permissions
    (map-insert guardian-access-matrix
      { asset-key: next-asset-id, guardian-identity: tx-sender }
      { permission-status: true }
    )

    ;; Update global counter
    (var-set total-relic-count next-asset-id)
    (ok next-asset-id)
  )
)

;; Narrative content retrieval function
(define-public (extract-relic-narrative (asset-key uint))
  (let
    (
      (vault-entry (unwrap! (map-get? quantum-relic-vault { asset-key: asset-key }) ERR-ASSET-NOT-FOUND))
    )
    (ok (get detailed-narrative vault-entry))
  )
)

;; Guardian access verification service
(define-public (validate-guardian-permissions (asset-key uint) (guardian-identity principal))
  (let
    (
      (access-record (map-get? guardian-access-matrix { asset-key: asset-key, guardian-identity: guardian-identity }))
    )
    (ok (is-some access-record))
  )
)

;; Classification tag enumeration utility
(define-public (enumerate-asset-classifications (asset-key uint))
  (let
    (
      (vault-entry (unwrap! (map-get? quantum-relic-vault { asset-key: asset-key }) ERR-ASSET-NOT-FOUND))
    )
    (ok (len (get classification-tags vault-entry)))
  )
)

;; Title format compliance checker
(define-public (verify-title-compliance (asset-title (string-ascii 64)))
  (ok (and (> (len asset-title) u0) (<= (len asset-title) u64)))
)

;; Guardian transition protocol
(define-public (execute-guardian-transition (asset-key uint) (successor-guardian principal))
  (let
    (
      (vault-entry (unwrap! (map-get? quantum-relic-vault { asset-key: asset-key }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (does-asset-exist-in-vault? asset-key) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get current-guardian vault-entry) tx-sender) ERR-IDENTITY-VERIFICATION-FAILED)

    ;; Execute guardian transfer
    (map-set quantum-relic-vault
      { asset-key: asset-key }
      (merge vault-entry { current-guardian: successor-guardian })
    )
    (ok true)
  )
)

;; Asset metadata modification service
(define-public (modify-relic-specifications (asset-key uint) (updated-title (string-ascii 64)) (updated-metrics uint) (updated-narrative (string-ascii 128)) (updated-tags (list 10 (string-ascii 32))))
  (let
    (
      (vault-entry (unwrap! (map-get? quantum-relic-vault { asset-key: asset-key }) ERR-ASSET-NOT-FOUND))
    )
    ;; Authorization and validation checks
    (asserts! (does-asset-exist-in-vault? asset-key) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get current-guardian vault-entry) tx-sender) ERR-IDENTITY-VERIFICATION-FAILED)
    (asserts! (and (> (len updated-title) u0) (< (len updated-title) u65)) ERR-TITLE-FORMAT-VIOLATION)
    (asserts! (and (> updated-metrics u0) (< updated-metrics u1000000000)) ERR-MEASUREMENT-OUT-OF-BOUNDS)
    (asserts! (and (> (len updated-narrative) u0) (< (len updated-narrative) u129)) ERR-TITLE-FORMAT-VIOLATION)
    (asserts! (validate-tag-collection? updated-tags) ERR-TITLE-FORMAT-VIOLATION)

    ;; Apply modifications to vault entry
    (map-set quantum-relic-vault
      { asset-key: asset-key }
      (merge vault-entry { 
        asset-title: updated-title, 
        physical-metrics: updated-metrics, 
        detailed-narrative: updated-narrative, 
        classification-tags: updated-tags 
      })
    )
    (ok true)
  )
)

;; Asset retirement protocol
(define-public (retire-quantum-relic (asset-key uint))
  (let
    (
      (vault-entry (unwrap! (map-get? quantum-relic-vault { asset-key: asset-key }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (does-asset-exist-in-vault? asset-key) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get current-guardian vault-entry) tx-sender) ERR-IDENTITY-VERIFICATION-FAILED)

    ;; Remove asset from active vault
    (map-delete quantum-relic-vault { asset-key: asset-key })
    (ok true)
  )
)

