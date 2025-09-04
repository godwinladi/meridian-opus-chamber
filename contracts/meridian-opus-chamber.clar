;; meridian-opus-chamber
;; Provides comprehensive cataloging for academic discourse preservation

;; System Authority and Error Code Definitions
(define-constant SOVEREIGN_CONTROLLER tx-sender)
(define-constant CODEX_NOT_FOUND_ERROR (err u301))
(define-constant FORBIDDEN_OPERATION_ERROR (err u305))
(define-constant DUPLICATE_MANUSCRIPT_ERROR (err u302))
(define-constant UNAUTHORIZED_ENTITY_ERROR (err u300))
(define-constant MALFORMED_TITLE_ERROR (err u303))
(define-constant INVALID_SIZE_PARAMETER_ERROR (err u304))

;; Manuscript Counter State Variable
(define-data-var global-manuscript-index uint u0)

;; Validation Helper Functions Section

;; Validates individual keyword structure and length constraints
(define-private (validate-single-keyword (term (string-ascii 40)))
  (and 
    (> (len term) u0)
    (< (len term) u41)
  )
)

;; Comprehensive keyword array validation with length and content checks
(define-private (validate-keyword-collection (term-list (list 8 (string-ascii 40))))
  (and
    (> (len term-list) u0)
    (<= (len term-list) u8)
    (is-eq (len (filter validate-single-keyword term-list)) (len term-list))
  )
)

;; Verifies manuscript existence within the registry database
(define-private (manuscript-registry-contains (codex-identifier uint))
  (is-some (map-get? intellectual-manuscripts { codex-identifier: codex-identifier }))
)

;; Authorization verification for manuscript ownership
(define-private (verify-manuscript-ownership (codex-identifier uint) (creator principal))
  (match (map-get? intellectual-manuscripts { codex-identifier: codex-identifier })
    manuscript-record (is-eq (get manuscript-creator manuscript-record) creator)
    false
  )
)

;; Retrieves manuscript size data with fallback handling
(define-private (extract-manuscript-size (codex-identifier uint))
  (default-to u0 
    (get manuscript-size 
      (map-get? intellectual-manuscripts { codex-identifier: codex-identifier })
    )
  )
)

;; Core Data Structure Definitions

;; Primary manuscript metadata storage mapping
(define-map intellectual-manuscripts
  { codex-identifier: uint }
  {
    manuscript-title: (string-ascii 80),
    manuscript-creator: principal,
    manuscript-size: uint,
    registration-block: uint,
    manuscript-summary: (string-ascii 256),
    manuscript-tags: (list 8 (string-ascii 40))
  }
)

;; Access control mapping for manuscript viewing permissions
(define-map permission-matrix
  { codex-identifier: uint, academic-user: principal }
  { viewing-authorized: bool }
)

;; Manuscript Submission and Registration Functions

;; Primary manuscript registration with comprehensive validation
(define-public (catalog-new-manuscript (title (string-ascii 80)) (size uint) (summary (string-ascii 256)) (tags (list 8 (string-ascii 40))))
  (let
    (
      (codex-identifier (+ (var-get global-manuscript-index) u1))
    )
    ;; Title validation block
    (asserts! (> (len title) u0) MALFORMED_TITLE_ERROR)
    (asserts! (< (len title) u81) MALFORMED_TITLE_ERROR)

    ;; Size constraint validation
    (asserts! (> size u0) INVALID_SIZE_PARAMETER_ERROR)
    (asserts! (< size u2000000000) INVALID_SIZE_PARAMETER_ERROR)

    ;; Summary validation block
    (asserts! (> (len summary) u0) MALFORMED_TITLE_ERROR)
    (asserts! (< (len summary) u257) MALFORMED_TITLE_ERROR)

    ;; Tag collection validation
    (asserts! (validate-keyword-collection tags) MALFORMED_TITLE_ERROR)

    ;; Create manuscript record in registry
    (map-insert intellectual-manuscripts
      { codex-identifier: codex-identifier }
      {
        manuscript-title: title,
        manuscript-creator: tx-sender,
        manuscript-size: size,
        registration-block: block-height,
        manuscript-summary: summary,
        manuscript-tags: tags
      }
    )

    ;; Establish initial access permissions for creator
    (map-insert permission-matrix
      { codex-identifier: codex-identifier, academic-user: tx-sender }
      { viewing-authorized: true }
    )

    ;; Increment global manuscript counter
    (var-set global-manuscript-index codex-identifier)
    (ok codex-identifier)
  )
)

;; Alternative registration implementation with enhanced structure
(define-public (register-intellectual-work (title (string-ascii 80)) (size uint) (summary (string-ascii 256)) (tags (list 8 (string-ascii 40))))
  (let
    (
      (codex-identifier (+ (var-get global-manuscript-index) u1))
    )
    ;; Comprehensive input validation suite
    (asserts! (> (len title) u0) MALFORMED_TITLE_ERROR)
    (asserts! (< (len title) u81) MALFORMED_TITLE_ERROR)
    (asserts! (> size u0) INVALID_SIZE_PARAMETER_ERROR)
    (asserts! (< size u2000000000) INVALID_SIZE_PARAMETER_ERROR)
    (asserts! (> (len summary) u0) MALFORMED_TITLE_ERROR)
    (asserts! (< (len summary) u257) MALFORMED_TITLE_ERROR)
    (asserts! (validate-keyword-collection tags) MALFORMED_TITLE_ERROR)

    ;; Insert manuscript into intellectual registry
    (map-insert intellectual-manuscripts
      { codex-identifier: codex-identifier }
      {
        manuscript-title: title,
        manuscript-creator: tx-sender,
        manuscript-size: size,
        registration-block: block-height,
        manuscript-summary: summary,
        manuscript-tags: tags
      }
    )

    ;; Configure creator access permissions
    (map-insert permission-matrix
      { codex-identifier: codex-identifier, academic-user: tx-sender }
      { viewing-authorized: true }
    )

    ;; Update sequence counter
    (var-set global-manuscript-index codex-identifier)
    (ok codex-identifier)
  )
)

;; Manuscript Management Functions

;; Updates existing manuscript metadata with ownership verification
(define-public (modify-manuscript-details (codex-identifier uint) (updated-title (string-ascii 80)) (updated-size uint) (updated-summary (string-ascii 256)) (updated-tags (list 8 (string-ascii 40))))
  (let
    (
      (manuscript-record (unwrap! (map-get? intellectual-manuscripts { codex-identifier: codex-identifier }) CODEX_NOT_FOUND_ERROR))
    )
    ;; Verify manuscript exists in registry
    (asserts! (manuscript-registry-contains codex-identifier) CODEX_NOT_FOUND_ERROR)
    ;; Confirm ownership authorization
    (asserts! (is-eq (get manuscript-creator manuscript-record) tx-sender) FORBIDDEN_OPERATION_ERROR)

    ;; Validate updated title parameters
    (asserts! (> (len updated-title) u0) MALFORMED_TITLE_ERROR)
    (asserts! (< (len updated-title) u81) MALFORMED_TITLE_ERROR)

    ;; Validate updated size parameters
    (asserts! (> updated-size u0) INVALID_SIZE_PARAMETER_ERROR)
    (asserts! (< updated-size u2000000000) INVALID_SIZE_PARAMETER_ERROR)

    ;; Validate updated summary parameters
    (asserts! (> (len updated-summary) u0) MALFORMED_TITLE_ERROR)
    (asserts! (< (len updated-summary) u257) MALFORMED_TITLE_ERROR)

    ;; Validate updated tag collection
    (asserts! (validate-keyword-collection updated-tags) MALFORMED_TITLE_ERROR)

    ;; Apply updates while preserving immutable fields
    (map-set intellectual-manuscripts
      { codex-identifier: codex-identifier }
      (merge manuscript-record { 
        manuscript-title: updated-title, 
        manuscript-size: updated-size, 
        manuscript-summary: updated-summary, 
        manuscript-tags: updated-tags 
      })
    )
    (ok true)
  )
)

;; Removes manuscript from registry with ownership verification
(define-public (remove-manuscript-entry (codex-identifier uint))
  (let
    (
      (manuscript-record (unwrap! (map-get? intellectual-manuscripts { codex-identifier: codex-identifier }) CODEX_NOT_FOUND_ERROR))
    )
    ;; Verify manuscript existence
    (asserts! (manuscript-registry-contains codex-identifier) CODEX_NOT_FOUND_ERROR)
    ;; Verify removal authorization
    (asserts! (is-eq (get manuscript-creator manuscript-record) tx-sender) FORBIDDEN_OPERATION_ERROR)

    ;; Execute manuscript removal from registry
    (map-delete intellectual-manuscripts { codex-identifier: codex-identifier })
    (ok true)
  )
)

;; Data Retrieval and Interface Functions

;; Constructs formatted manuscript display for user interfaces
(define-public (build-manuscript-presentation (codex-identifier uint))
  (let
    (
      (manuscript-record (unwrap! (map-get? intellectual-manuscripts { codex-identifier: codex-identifier }) CODEX_NOT_FOUND_ERROR))
    )
    ;; Generate structured display object
    (ok {
      page-title: "Intellectual Manuscript Details",
      manuscript-title: (get manuscript-title manuscript-record),
      manuscript-creator: (get manuscript-creator manuscript-record),
      manuscript-summary: (get manuscript-summary manuscript-record),
      manuscript-tags: (get manuscript-tags manuscript-record)
    })
  )
)

;; Generates comprehensive manuscript view for rendering systems
(define-public (construct-manuscript-overview (codex-identifier uint))
  (let
    (
      (manuscript-record (unwrap! (map-get? intellectual-manuscripts { codex-identifier: codex-identifier }) CODEX_NOT_FOUND_ERROR))
    )
    ;; Build complete data structure for display
    (ok {
      title: (get manuscript-title manuscript-record),
      creator: (get manuscript-creator manuscript-record),
      size: (get manuscript-size manuscript-record),
      summary: (get manuscript-summary manuscript-record),
      tags: (get manuscript-tags manuscript-record)
    })
  )
)

;; Optimized Data Access Functions

;; Retrieves essential manuscript information with minimal resource usage
(define-public (fetch-manuscript-essentials (codex-identifier uint))
  (let
    (
      (manuscript-record (unwrap! (map-get? intellectual-manuscripts { codex-identifier: codex-identifier }) CODEX_NOT_FOUND_ERROR))
    )
    ;; Return core identification data only
    (ok {
      manuscript-title: (get manuscript-title manuscript-record),
      manuscript-creator: (get manuscript-creator manuscript-record),
      manuscript-size: (get manuscript-size manuscript-record)
    })
  )
)

;; Ultra-lightweight manuscript identification retrieval
(define-public (extract-manuscript-basics (codex-identifier uint))
  (let
    (
      (manuscript-record (unwrap! (map-get? intellectual-manuscripts { codex-identifier: codex-identifier }) CODEX_NOT_FOUND_ERROR))
    )
    ;; Return minimal identification data for maximum efficiency
    (ok {
      manuscript-title: (get manuscript-title manuscript-record),
      manuscript-creator: (get manuscript-creator manuscript-record)
    })
  )
)

;; Dedicated summary extraction function for quick access
(define-public (obtain-manuscript-summary (codex-identifier uint))
  (let
    (
      (manuscript-record (unwrap! (map-get? intellectual-manuscripts { codex-identifier: codex-identifier }) CODEX_NOT_FOUND_ERROR))
    )
    (ok (get manuscript-summary manuscript-record))
  )
)

;; Input Validation and Quality Assurance Functions

;; Comprehensive submission validation suite for data integrity
(define-public (validate-submission-parameters (title (string-ascii 80)) (size uint) (summary (string-ascii 256)) (tags (list 8 (string-ascii 40))))
  (begin
    ;; Title parameter validation
    (asserts! (> (len title) u0) MALFORMED_TITLE_ERROR)
    (asserts! (< (len title) u81) MALFORMED_TITLE_ERROR)

    ;; Size parameter validation
    (asserts! (> size u0) INVALID_SIZE_PARAMETER_ERROR)
    (asserts! (< size u2000000000) INVALID_SIZE_PARAMETER_ERROR)

    ;; Summary parameter validation
    (asserts! (> (len summary) u0) MALFORMED_TITLE_ERROR)
    (asserts! (< (len summary) u257) MALFORMED_TITLE_ERROR)

    ;; Tag collection parameter validation
    (asserts! (validate-keyword-collection tags) MALFORMED_TITLE_ERROR)

    ;; All validation checks passed successfully
    (ok true)
  )
)

