;; Hypernova-Manuscript-Citadel-Core
;; This contract manages the registration, storage, and access control of scholarly manuscripts
;; within a blockchain-based repository ecosystem

;; System Administrator Configuration
(define-constant QUANTUM_HUB_ADMIN tx-sender)

;; Error Response Constants for Exception Handling
(define-constant ERR_FORBIDDEN_OPERATION (err u300))
(define-constant ERR_MANUSCRIPT_NOT_FOUND (err u301))
(define-constant ERR_DUPLICATE_MANUSCRIPT_ENTRY (err u302))
(define-constant ERR_INVALID_MANUSCRIPT_IDENTIFIER (err u303))
(define-constant ERR_MANUSCRIPT_CONTENT_SIZE_VIOLATION (err u304))
(define-constant ERR_PERMISSION_DENIED_ACCESS (err u305))

;; Global Manuscript Counter Variable
(define-data-var global-manuscript-counter uint u0)

;; Manuscript Repository Storage Map
(define-map manuscript-vault
  { manuscript-uid: uint }
  {
    manuscript-heading: (string-ascii 80),
    manuscript-creator: principal,
    manuscript-byte-size: uint,
    registration-block-height: uint,
    manuscript-synopsis: (string-ascii 256),
    manuscript-tags: (list 8 (string-ascii 40))
  }
)

;; Access Permission Registry Map
(define-map permission-ledger
  { manuscript-uid: uint, authorized-researcher: principal }
  { viewing-privilege: bool }
)

;; Manuscript Ownership Verification Function
(define-private (verify-manuscript-ownership (manuscript-uid uint) (claimant-address principal))
  (match (map-get? manuscript-vault { manuscript-uid: manuscript-uid })
    manuscript-record (is-eq (get manuscript-creator manuscript-record) claimant-address)
    false
  )
)

;; Manuscript Storage Size Retrieval Function
(define-private (fetch-manuscript-storage-size (manuscript-uid uint))
  (default-to u0 
    (get manuscript-byte-size 
      (map-get? manuscript-vault { manuscript-uid: manuscript-uid })
    )
  )
)

;; Manuscript Registry Existence Check Function
(define-private (check-manuscript-registry-existence (manuscript-uid uint))
  (is-some (map-get? manuscript-vault { manuscript-uid: manuscript-uid }))
)

;; Individual Tag Validation Helper Function
(define-private (validate-single-tag (tag-element (string-ascii 40)))
  (and 
    (> (len tag-element) u0)
    (< (len tag-element) u41)
  )
)

;; Complete Tag Collection Validation Function
(define-private (validate-tag-collection (tag-array (list 8 (string-ascii 40))))
  (and
    (> (len tag-array) u0)
    (<= (len tag-array) u8)
    (is-eq (len (filter validate-single-tag tag-array)) (len tag-array))
  )
)

;; Manuscript Registration and Storage Function
(define-public (register-new-manuscript (heading (string-ascii 80)) (content-size uint) (synopsis (string-ascii 256)) (tag-collection (list 8 (string-ascii 40))))
  (let
    (
      (next-manuscript-uid (+ (var-get global-manuscript-counter) u1))
    )
    ;; Comprehensive Input Validation Block
    (asserts! (> (len heading) u0) ERR_INVALID_MANUSCRIPT_IDENTIFIER)
    (asserts! (< (len heading) u81) ERR_INVALID_MANUSCRIPT_IDENTIFIER)
    (asserts! (> content-size u0) ERR_MANUSCRIPT_CONTENT_SIZE_VIOLATION)
    (asserts! (< content-size u2000000000) ERR_MANUSCRIPT_CONTENT_SIZE_VIOLATION)
    (asserts! (> (len synopsis) u0) ERR_INVALID_MANUSCRIPT_IDENTIFIER)
    (asserts! (< (len synopsis) u257) ERR_INVALID_MANUSCRIPT_IDENTIFIER)
    (asserts! (validate-tag-collection tag-collection) ERR_INVALID_MANUSCRIPT_IDENTIFIER)

    ;; Register Manuscript in Primary Storage Vault
    (map-insert manuscript-vault
      { manuscript-uid: next-manuscript-uid }
      {
        manuscript-heading: heading,
        manuscript-creator: tx-sender,
        manuscript-byte-size: content-size,
        registration-block-height: block-height,
        manuscript-synopsis: synopsis,
        manuscript-tags: tag-collection
      }
    )

    ;; Initialize Creator Access Permissions
    (map-insert permission-ledger
      { manuscript-uid: next-manuscript-uid, authorized-researcher: tx-sender }
      { viewing-privilege: true }
    )

    ;; Update Global Manuscript Counter
    (var-set global-manuscript-counter next-manuscript-uid)
    (ok next-manuscript-uid)
  )
)

;; Enhanced Manuscript Cataloging Function with Alternative Implementation
(define-public (catalog-manuscript-entry (title-text (string-ascii 80)) (file-size uint) (description-text (string-ascii 256)) (keyword-list (list 8 (string-ascii 40))))
  (let
    (
      (manuscript-identifier (+ (var-get global-manuscript-counter) u1))
    )
    ;; Rigorous Parameter Validation Suite
    (asserts! (> (len title-text) u0) ERR_INVALID_MANUSCRIPT_IDENTIFIER)
    (asserts! (< (len title-text) u81) ERR_INVALID_MANUSCRIPT_IDENTIFIER)
    (asserts! (> file-size u0) ERR_MANUSCRIPT_CONTENT_SIZE_VIOLATION)
    (asserts! (< file-size u2000000000) ERR_MANUSCRIPT_CONTENT_SIZE_VIOLATION)
    (asserts! (> (len description-text) u0) ERR_INVALID_MANUSCRIPT_IDENTIFIER)
    (asserts! (< (len description-text) u257) ERR_INVALID_MANUSCRIPT_IDENTIFIER)
    (asserts! (validate-tag-collection keyword-list) ERR_INVALID_MANUSCRIPT_IDENTIFIER)

    ;; Manuscript Vault Registration Process
    (map-insert manuscript-vault
      { manuscript-uid: manuscript-identifier }
      {
        manuscript-heading: title-text,
        manuscript-creator: tx-sender,
        manuscript-byte-size: file-size,
        registration-block-height: block-height,
        manuscript-synopsis: description-text,
        manuscript-tags: keyword-list
      }
    )

    ;; Permission Initialization for Manuscript Creator
    (map-insert permission-ledger
      { manuscript-uid: manuscript-identifier, authorized-researcher: tx-sender }
      { viewing-privilege: true }
    )

    ;; Global Counter Increment Operation
    (var-set global-manuscript-counter manuscript-identifier)
    (ok manuscript-identifier)
  )
)

;; Manuscript Metadata Update and Revision Function
(define-public (revise-manuscript-details (manuscript-uid uint) (updated-heading (string-ascii 80)) (updated-size uint) (updated-synopsis (string-ascii 256)) (updated-tags (list 8 (string-ascii 40))))
  (let
    (
      (current-manuscript-data (unwrap! (map-get? manuscript-vault { manuscript-uid: manuscript-uid }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Manuscript Existence Verification
    (asserts! (check-manuscript-registry-existence manuscript-uid) ERR_MANUSCRIPT_NOT_FOUND)
    ;; Creator Authority Verification
    (asserts! (is-eq (get manuscript-creator current-manuscript-data) tx-sender) ERR_PERMISSION_DENIED_ACCESS)

    ;; Updated Metadata Validation Block
    (asserts! (> (len updated-heading) u0) ERR_INVALID_MANUSCRIPT_IDENTIFIER)
    (asserts! (< (len updated-heading) u81) ERR_INVALID_MANUSCRIPT_IDENTIFIER)
    (asserts! (> updated-size u0) ERR_MANUSCRIPT_CONTENT_SIZE_VIOLATION)
    (asserts! (< updated-size u2000000000) ERR_MANUSCRIPT_CONTENT_SIZE_VIOLATION)
    (asserts! (> (len updated-synopsis) u0) ERR_INVALID_MANUSCRIPT_IDENTIFIER)
    (asserts! (< (len updated-synopsis) u257) ERR_INVALID_MANUSCRIPT_IDENTIFIER)
    (asserts! (validate-tag-collection updated-tags) ERR_INVALID_MANUSCRIPT_IDENTIFIER)

    ;; Manuscript Record Update While Preserving Immutable Fields
    (map-set manuscript-vault
      { manuscript-uid: manuscript-uid }
      (merge current-manuscript-data { 
        manuscript-heading: updated-heading, 
        manuscript-byte-size: updated-size, 
        manuscript-synopsis: updated-synopsis, 
        manuscript-tags: updated-tags 
      })
    )
    (ok true)
  )
)

;; Manuscript Removal and Withdrawal Function
(define-public (remove-manuscript-from-vault (manuscript-uid uint))
  (let
    (
      (target-manuscript-data (unwrap! (map-get? manuscript-vault { manuscript-uid: manuscript-uid }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Manuscript Registry Existence Check
    (asserts! (check-manuscript-registry-existence manuscript-uid) ERR_MANUSCRIPT_NOT_FOUND)
    ;; Creator Authorization Verification
    (asserts! (is-eq (get manuscript-creator target-manuscript-data) tx-sender) ERR_PERMISSION_DENIED_ACCESS)

    ;; Manuscript Vault Removal Operation
    (map-delete manuscript-vault { manuscript-uid: manuscript-uid })
    (ok true)
  )
)

;; User Interface Data Structure Generation Function
(define-public (build-manuscript-display-object (manuscript-uid uint))
  (let
    (
      (manuscript-record (unwrap! (map-get? manuscript-vault { manuscript-uid: manuscript-uid }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Display Object Construction for UI Layer
    (ok {
      display-header: "Quantum Manuscript Archive Details",
      manuscript-title: (get manuscript-heading manuscript-record),
      manuscript-author: (get manuscript-creator manuscript-record),
      manuscript-abstract: (get manuscript-synopsis manuscript-record),
      manuscript-keywords: (get manuscript-tags manuscript-record)
    })
  )
)

;; Formatted Manuscript View Generation Function
(define-public (construct-manuscript-presentation (manuscript-uid uint))
  (let
    (
      (manuscript-data-record (unwrap! (map-get? manuscript-vault { manuscript-uid: manuscript-uid }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Presentation Data Structure Assembly
    (ok {
      title-field: (get manuscript-heading manuscript-data-record),
      author-field: (get manuscript-creator manuscript-data-record),
      size-field: (get manuscript-byte-size manuscript-data-record),
      abstract-field: (get manuscript-synopsis manuscript-data-record),
      keywords-field: (get manuscript-tags manuscript-data-record)
    })
  )
)

;; Efficient Manuscript Information Retrieval Function
(define-public (fetch-manuscript-essentials (manuscript-uid uint))
  (let
    (
      (manuscript-core-data (unwrap! (map-get? manuscript-vault { manuscript-uid: manuscript-uid }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Core Information Extraction for Efficiency
    (ok {
      manuscript-title: (get manuscript-heading manuscript-core-data),
      manuscript-author: (get manuscript-creator manuscript-core-data),
      manuscript-size: (get manuscript-byte-size manuscript-core-data)
    })
  )
)

;; Optimized Minimal Manuscript Data Function
(define-public (extract-manuscript-minimal-data (manuscript-uid uint))
  (let
    (
      (manuscript-basic-info (unwrap! (map-get? manuscript-vault { manuscript-uid: manuscript-uid }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Minimal Data Extraction for Maximum Performance
    (ok {
      manuscript-title: (get manuscript-heading manuscript-basic-info),
      manuscript-author: (get manuscript-creator manuscript-basic-info)
    })
  )
)

;; Dedicated Synopsis Retrieval Function
(define-public (extract-manuscript-synopsis (manuscript-uid uint))
  (let
    (
      (manuscript-info-record (unwrap! (map-get? manuscript-vault { manuscript-uid: manuscript-uid }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    (ok (get manuscript-synopsis manuscript-info-record))
  )
)

;; Comprehensive Manuscript Submission Validation Suite
(define-public (validate-manuscript-parameters (title-input (string-ascii 80)) (size-input uint) (synopsis-input (string-ascii 256)) (tags-input (list 8 (string-ascii 40))))
  (begin
    ;; Title Parameter Validation Block
    (asserts! (> (len title-input) u0) ERR_INVALID_MANUSCRIPT_IDENTIFIER)
    (asserts! (< (len title-input) u81) ERR_INVALID_MANUSCRIPT_IDENTIFIER)

    ;; Size Parameter Validation Block
    (asserts! (> size-input u0) ERR_MANUSCRIPT_CONTENT_SIZE_VIOLATION)
    (asserts! (< size-input u2000000000) ERR_MANUSCRIPT_CONTENT_SIZE_VIOLATION)

    ;; Synopsis Length Validation Block
    (asserts! (> (len synopsis-input) u0) ERR_INVALID_MANUSCRIPT_IDENTIFIER)
    (asserts! (< (len synopsis-input) u257) ERR_INVALID_MANUSCRIPT_IDENTIFIER)

    ;; Tag Collection Validation Block
    (asserts! (validate-tag-collection tags-input) ERR_INVALID_MANUSCRIPT_IDENTIFIER)

    ;; Complete Validation Success Response
    (ok true)
  )
)

