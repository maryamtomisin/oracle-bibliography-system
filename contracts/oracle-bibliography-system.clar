;; oracle-bibliography-system
;; Advanced blockchain-based scholarly document management system for distributed knowledge networks

;; System-wide error code definitions
(define-constant NEXUS_OWNER tx-sender)
(define-constant ERR_FORBIDDEN_ACTION (err u305))
(define-constant ERR_INVALID_CREDENTIALS (err u300))
(define-constant ERR_DOCUMENT_NOT_FOUND (err u301))
(define-constant ERR_DUPLICATE_ENTRY (err u302))
(define-constant ERR_TITLE_VALIDATION_FAILED (err u303))
(define-constant ERR_SIZE_LIMIT_EXCEEDED (err u304))

;; Document sequence tracking mechanism
(define-data-var manuscript-counter uint u0)

;; Core data storage architectures
(define-map scholarly-manuscripts
  { manuscript-id: uint }
  {
    document-title: (string-ascii 80),
    primary-contributor: principal,
    file-size-bytes: uint,
    registration-height: uint,
    research-summary: (string-ascii 256),
    taxonomy-tags: (list 8 (string-ascii 40))
  }
)

(define-map researcher-permissions
  { manuscript-id: uint, scholar: principal }
  { access-granted: bool }
)

;; Validation helper functions for data integrity
(define-private (manuscript-registered (doc-id uint))
  (is-some (map-get? scholarly-manuscripts { manuscript-id: doc-id }))
)

(define-private (valid-taxonomy-item (tag (string-ascii 40)))
  (and 
    (> (len tag) u0)
    (< (len tag) u41)
  )
)

(define-private (taxonomy-collection-valid (tag-list (list 8 (string-ascii 40))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u8)
    (is-eq (len (filter valid-taxonomy-item tag-list)) (len tag-list))
  )
)

(define-private (verify-authorship (doc-id uint) (contributor principal))
  (match (map-get? scholarly-manuscripts { manuscript-id: doc-id })
    document-info (is-eq (get primary-contributor document-info) contributor)
    false
  )
)

(define-private (extract-file-size (doc-id uint))
  (default-to u0 
    (get file-size-bytes 
      (map-get? scholarly-manuscripts { manuscript-id: doc-id })
    )
  )
)

;; Comprehensive validation framework for submissions
(define-public (validate-manuscript-data (title (string-ascii 80)) (size uint) (summary (string-ascii 256)) (tags (list 8 (string-ascii 40))))
  (begin
    ;; Title constraint verification
    (asserts! (> (len title) u0) ERR_TITLE_VALIDATION_FAILED)
    (asserts! (< (len title) u81) ERR_TITLE_VALIDATION_FAILED)

    ;; File size boundary checking
    (asserts! (> size u0) ERR_SIZE_LIMIT_EXCEEDED)
    (asserts! (< size u2000000000) ERR_SIZE_LIMIT_EXCEEDED)

    ;; Summary length validation
    (asserts! (> (len summary) u0) ERR_TITLE_VALIDATION_FAILED)
    (asserts! (< (len summary) u257) ERR_TITLE_VALIDATION_FAILED)

    ;; Taxonomy structure validation
    (asserts! (taxonomy-collection-valid tags) ERR_TITLE_VALIDATION_FAILED)

    ;; Return success indicator
    (ok true)
  )
)

;; Primary manuscript registration interface
(define-public (register-research-document (title (string-ascii 80)) (size uint) (summary (string-ascii 256)) (tags (list 8 (string-ascii 40))))
  (let
    (
      (new-manuscript-id (+ (var-get manuscript-counter) u1))
    )
    ;; Execute comprehensive validation checks
    (asserts! (> (len title) u0) ERR_TITLE_VALIDATION_FAILED)
    (asserts! (< (len title) u81) ERR_TITLE_VALIDATION_FAILED)
    (asserts! (> size u0) ERR_SIZE_LIMIT_EXCEEDED)
    (asserts! (< size u2000000000) ERR_SIZE_LIMIT_EXCEEDED)
    (asserts! (> (len summary) u0) ERR_TITLE_VALIDATION_FAILED)
    (asserts! (< (len summary) u257) ERR_TITLE_VALIDATION_FAILED)
    (asserts! (taxonomy-collection-valid tags) ERR_TITLE_VALIDATION_FAILED)

    ;; Initialize manuscript record in repository
    (map-insert scholarly-manuscripts
      { manuscript-id: new-manuscript-id }
      {
        document-title: title,
        primary-contributor: tx-sender,
        file-size-bytes: size,
        registration-height: block-height,
        research-summary: summary,
        taxonomy-tags: tags
      }
    )

    ;; Establish baseline access permissions for author
    (map-insert researcher-permissions
      { manuscript-id: new-manuscript-id, scholar: tx-sender }
      { access-granted: true }
    )

    ;; Advance global manuscript counter
    (var-set manuscript-counter new-manuscript-id)
    (ok new-manuscript-id)
  )
)

;; Streamlined document archival function  
(define-public (archive-scholarly-work (title (string-ascii 80)) (size uint) (summary (string-ascii 256)) (tags (list 8 (string-ascii 40))))
  (let
    (
      (document-identifier (+ (var-get manuscript-counter) u1))
    )
    ;; Multi-layer validation protocol
    (asserts! (> (len title) u0) ERR_TITLE_VALIDATION_FAILED)
    (asserts! (< (len title) u81) ERR_TITLE_VALIDATION_FAILED)
    (asserts! (> size u0) ERR_SIZE_LIMIT_EXCEEDED)
    (asserts! (< size u2000000000) ERR_SIZE_LIMIT_EXCEEDED)
    (asserts! (> (len summary) u0) ERR_TITLE_VALIDATION_FAILED)
    (asserts! (< (len summary) u257) ERR_TITLE_VALIDATION_FAILED)
    (asserts! (taxonomy-collection-valid tags) ERR_TITLE_VALIDATION_FAILED)

    ;; Commit document metadata to blockchain storage
    (map-insert scholarly-manuscripts
      { manuscript-id: document-identifier }
      {
        document-title: title,
        primary-contributor: tx-sender,
        file-size-bytes: size,
        registration-height: block-height,
        research-summary: summary,
        taxonomy-tags: tags
      }
    )

    ;; Initialize author access control matrix
    (map-insert researcher-permissions
      { manuscript-id: document-identifier, scholar: tx-sender }
      { access-granted: true }
    )

    ;; Update system-wide document counter
    (var-set manuscript-counter document-identifier)
    (ok document-identifier)
  )
)

;; Manuscript metadata modification interface
(define-public (modify-document-attributes (doc-id uint) (updated-title (string-ascii 80)) (updated-size uint) (updated-summary (string-ascii 256)) (updated-tags (list 8 (string-ascii 40))))
  (let
    (
      (current-document (unwrap! (map-get? scholarly-manuscripts { manuscript-id: doc-id }) ERR_DOCUMENT_NOT_FOUND))
    )
    ;; Verify document existence in repository
    (asserts! (manuscript-registered doc-id) ERR_DOCUMENT_NOT_FOUND)
    ;; Authenticate modification request against original author
    (asserts! (is-eq (get primary-contributor current-document) tx-sender) ERR_FORBIDDEN_ACTION)

    ;; Execute validation on updated attributes
    (asserts! (> (len updated-title) u0) ERR_TITLE_VALIDATION_FAILED)
    (asserts! (< (len updated-title) u81) ERR_TITLE_VALIDATION_FAILED)
    (asserts! (> updated-size u0) ERR_SIZE_LIMIT_EXCEEDED)
    (asserts! (< updated-size u2000000000) ERR_SIZE_LIMIT_EXCEEDED)
    (asserts! (> (len updated-summary) u0) ERR_TITLE_VALIDATION_FAILED)
    (asserts! (< (len updated-summary) u257) ERR_TITLE_VALIDATION_FAILED)
    (asserts! (taxonomy-collection-valid updated-tags) ERR_TITLE_VALIDATION_FAILED)

    ;; Execute selective attribute updates preserving immutable data
    (map-set scholarly-manuscripts
      { manuscript-id: doc-id }
      (merge current-document { 
        document-title: updated-title, 
        file-size-bytes: updated-size, 
        research-summary: updated-summary, 
        taxonomy-tags: updated-tags 
      })
    )
    (ok true)
  )
)

;; Document removal protocol from repository
(define-public (remove-manuscript-entry (doc-id uint))
  (let
    (
      (target-document (unwrap! (map-get? scholarly-manuscripts { manuscript-id: doc-id }) ERR_DOCUMENT_NOT_FOUND))
    )
    ;; Confirm document exists within system
    (asserts! (manuscript-registered doc-id) ERR_DOCUMENT_NOT_FOUND)
    ;; Verify removal authorization via authorship
    (asserts! (is-eq (get primary-contributor target-document) tx-sender) ERR_FORBIDDEN_ACTION)

    ;; Execute document purge from repository
    (map-delete scholarly-manuscripts { manuscript-id: doc-id })
    (ok true)
  )
)

;; Interface generation utilities for frontend systems

;; Comprehensive document view constructor
(define-public (build-document-interface (doc-id uint))
  (let
    (
      (document-record (unwrap! (map-get? scholarly-manuscripts { manuscript-id: doc-id }) ERR_DOCUMENT_NOT_FOUND))
    )
    ;; Assemble structured interface data object
    (ok {
      page-title: "Quantum Repository Document View",
      document-title: (get document-title document-record),
      primary-contributor: (get primary-contributor document-record),
      research-summary: (get research-summary document-record),
      taxonomy-tags: (get taxonomy-tags document-record)
    })
  )
)

;; Formatted manuscript presentation generator
(define-public (construct-manuscript-display (doc-id uint))
  (let
    (
      (manuscript-data (unwrap! (map-get? scholarly-manuscripts { manuscript-id: doc-id }) ERR_DOCUMENT_NOT_FOUND))
    )
    ;; Generate comprehensive presentation structure
    (ok {
      title: (get document-title manuscript-data),
      author: (get primary-contributor manuscript-data),
      size: (get file-size-bytes manuscript-data),
      abstract: (get research-summary manuscript-data),
      keywords: (get taxonomy-tags manuscript-data)
    })
  )
)

;; Efficient data retrieval functions optimized for performance

;; Essential manuscript information extractor
(define-public (fetch-document-essentials (doc-id uint))
  (let
    (
      (manuscript-info (unwrap! (map-get? scholarly-manuscripts { manuscript-id: doc-id }) ERR_DOCUMENT_NOT_FOUND))
    )
    ;; Return core identification attributes only
    (ok {
      document-title: (get document-title manuscript-info),
      primary-contributor: (get primary-contributor manuscript-info),
      file-size-bytes: (get file-size-bytes manuscript-info)
    })
  )
)
;; Optimized function reduces computational overhead by limiting returned data

;; Minimal manuscript lookup for high-frequency operations
(define-public (get-document-basics (doc-id uint))
  (let
    (
      (document-details (unwrap! (map-get? scholarly-manuscripts { manuscript-id: doc-id }) ERR_DOCUMENT_NOT_FOUND))
    )
    ;; Extract minimal identification data for maximum efficiency
    (ok {
      document-title: (get document-title document-details),
      primary-contributor: (get primary-contributor document-details)
    })
  )
)
;; Ultra-lightweight function for rapid document identification

;; Research summary extraction utility
(define-public (extract-research-abstract (doc-id uint))
  (let
    (
      (manuscript-record (unwrap! (map-get? scholarly-manuscripts { manuscript-id: doc-id }) ERR_DOCUMENT_NOT_FOUND))
    )
    (ok (get research-summary manuscript-record))
  )
)

