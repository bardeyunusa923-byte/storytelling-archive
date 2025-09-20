;; story-registry
;; Core contract for registering and managing oral history stories with blockchain timestamping
;; Provides immutable proof of story authenticity and chronological ordering

;; ==============================================================================
;; CONSTANTS
;; ==============================================================================

;; Error codes for comprehensive error handling
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-STORY-NOT-FOUND (err u101))
(define-constant ERR-STORY-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-TITLE (err u103))
(define-constant ERR-INVALID-CONTENT-HASH (err u104))
(define-constant ERR-INVALID-METADATA (err u105))
(define-constant ERR-STORY-LOCKED (err u106))
(define-constant ERR-INSUFFICIENT-PAYMENT (err u107))
(define-constant ERR-TRANSFER-FAILED (err u108))

;; System configuration constants
(define-constant STORY-REGISTRATION-FEE u1000000) ;; 1 STX in microSTX
(define-constant MAX-TITLE-LENGTH u200)
(define-constant MAX-NARRATOR-LENGTH u100)
(define-constant MAX-LANGUAGE-LENGTH u20)
(define-constant MAX-CATEGORY-LENGTH u50)
(define-constant CONTENT-HASH-LENGTH u64)

;; Contract deployer (admin)
(define-constant CONTRACT-OWNER tx-sender)

;; ==============================================================================
;; DATA STRUCTURES
;; ==============================================================================

;; Core story data structure containing all essential metadata
(define-map stories
  { story-id: uint }
  {
    title: (string-ascii 200),
    narrator: (string-ascii 100),
    content-hash: (string-ascii 64),
    timestamp: uint,
    block-height: uint,
    language: (string-ascii 20),
    category: (string-ascii 50),
    duration-minutes: uint,
    location: (string-ascii 100),
    cultural-context: (string-ascii 100),
    is-verified: bool,
    is-public: bool,
    owner: principal,
    verification-score: uint,
    total-views: uint
  }
)

;; Track story ownership and permissions
(define-map story-owners
  { story-id: uint }
  { owner: principal, created-at: uint }
)

;; Story verification tracking by trusted validators
(define-map story-verifications
  { story-id: uint, verifier: principal }
  { verified-at: uint, verification-notes: (string-ascii 200) }
)

;; Access control for private stories
(define-map story-access
  { story-id: uint, accessor: principal }
  { granted-at: uint, granted-by: principal }
)

;; Trusted verifier management
(define-map trusted-verifiers
  { verifier: principal }
  { added-at: uint, added-by: principal, is-active: bool }
)

;; Story categories for organization
(define-map story-categories
  { category: (string-ascii 50) }
  { description: (string-ascii 200), story-count: uint }
)

;; ==============================================================================
;; DATA VARIABLES
;; ==============================================================================

;; Global counters and system state
(define-data-var next-story-id uint u1)
(define-data-var total-stories uint u0)
(define-data-var total-verified-stories uint u0)
(define-data-var contract-balance uint u0)
(define-data-var registration-enabled bool true)

;; ==============================================================================
;; PRIVATE HELPER FUNCTIONS
;; ==============================================================================

;; Validate story title format and length
(define-private (is-valid-title (title (string-ascii 200)))
  (and
    (> (len title) u0)
    (<= (len title) MAX-TITLE-LENGTH)
    (not (is-eq title ""))
  )
)

;; Validate content hash format (should be hex string)
(define-private (is-valid-content-hash (hash (string-ascii 64)))
  (and
    (is-eq (len hash) CONTENT-HASH-LENGTH)
    (not (is-eq hash ""))
  )
)

;; Validate narrator name
(define-private (is-valid-narrator (narrator (string-ascii 100)))
  (and
    (> (len narrator) u0)
    (<= (len narrator) MAX-NARRATOR-LENGTH)
  )
)

;; Check if caller is contract owner
(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT-OWNER)
)

;; Check if story exists
(define-private (story-exists (story-id uint))
  (is-some (map-get? stories { story-id: story-id }))
)

;; Calculate verification score based on number of verifications
(define-private (calculate-verification-score (story-id uint))
  (let (
    (verifier-count (len (get-story-verifiers story-id)))
  )
    (if (>= verifier-count u3) u100
        (if (>= verifier-count u2) u75
            (if (>= verifier-count u1) u50 u0)
        )
    )
  )
)

;; ==============================================================================
;; PUBLIC FUNCTIONS - CORE STORY MANAGEMENT
;; ==============================================================================

;; Register a new story with comprehensive metadata
(define-public (register-story
    (title (string-ascii 200))
    (narrator (string-ascii 100))
    (content-hash (string-ascii 64))
    (language (string-ascii 20))
    (category (string-ascii 50))
    (duration-minutes uint)
    (location (string-ascii 100))
    (cultural-context (string-ascii 100))
    (is-public bool)
  )
  (let (
    (story-id (var-get next-story-id))
    (current-block stacks-block-height)
    (current-time (unwrap-panic (get-stacks-block-info? time current-block)))
  )
    ;; Validate inputs
    (asserts! (var-get registration-enabled) ERR-NOT-AUTHORIZED)
    (asserts! (is-valid-title title) ERR-INVALID-TITLE)
    (asserts! (is-valid-narrator narrator) ERR-INVALID-METADATA)
    (asserts! (is-valid-content-hash content-hash) ERR-INVALID-CONTENT-HASH)
    (asserts! (> duration-minutes u0) ERR-INVALID-METADATA)
    
    ;; Process registration fee
    (try! (stx-transfer? STORY-REGISTRATION-FEE tx-sender (as-contract tx-sender)))
    
    ;; Store story data
    (map-set stories
      { story-id: story-id }
      {
        title: title,
        narrator: narrator,
        content-hash: content-hash,
        timestamp: current-time,
        block-height: current-block,
        language: language,
        category: category,
        duration-minutes: duration-minutes,
        location: location,
        cultural-context: cultural-context,
        is-verified: false,
        is-public: is-public,
        owner: tx-sender,
        verification-score: u0,
        total-views: u0
      }
    )
    
    ;; Set ownership
    (map-set story-owners
      { story-id: story-id }
      { owner: tx-sender, created-at: current-time }
    )
    
    ;; Update category count
    (update-category-count category)
    
    ;; Update global counters
    (var-set next-story-id (+ story-id u1))
    (var-set total-stories (+ (var-get total-stories) u1))
    (var-set contract-balance (+ (var-get contract-balance) STORY-REGISTRATION-FEE))
    
    (ok story-id)
  )
)

;; Verify a story by a trusted verifier
(define-public (verify-story
    (story-id uint)
    (verification-notes (string-ascii 200))
  )
  (let (
    (story (unwrap! (map-get? stories { story-id: story-id }) ERR-STORY-NOT-FOUND))
    (verifier-info (unwrap! (map-get? trusted-verifiers { verifier: tx-sender }) ERR-NOT-AUTHORIZED))
    (current-time (unwrap-panic (get-stacks-block-info? time stacks-block-height)))
  )
    ;; Verify caller is active trusted verifier
    (asserts! (get is-active verifier-info) ERR-NOT-AUTHORIZED)
    
    ;; Record verification
    (map-set story-verifications
      { story-id: story-id, verifier: tx-sender }
      { verified-at: current-time, verification-notes: verification-notes }
    )
    
    ;; Update story verification status and score
    (let (
      (new-score (calculate-verification-score story-id))
    )
      (map-set stories
        { story-id: story-id }
        (merge story {
          is-verified: (>= new-score u50),
          verification-score: new-score
        })
      )
      
      ;; Update global verified count if newly verified
      (if (and (>= new-score u50) (not (get is-verified story)))
        (var-set total-verified-stories (+ (var-get total-verified-stories) u1))
        true
      )
    )
    
    (ok true)
  )
)

;; Grant access to a private story
(define-public (grant-story-access
    (story-id uint)
    (accessor principal)
  )
  (let (
    (story (unwrap! (map-get? stories { story-id: story-id }) ERR-STORY-NOT-FOUND))
    (owner-info (unwrap! (map-get? story-owners { story-id: story-id }) ERR-STORY-NOT-FOUND))
    (current-time (unwrap-panic (get-stacks-block-info? time stacks-block-height)))
  )
    ;; Only story owner can grant access
    (asserts! (is-eq tx-sender (get owner owner-info)) ERR-NOT-AUTHORIZED)
    
    ;; Grant access
    (map-set story-access
      { story-id: story-id, accessor: accessor }
      { granted-at: current-time, granted-by: tx-sender }
    )
    
    (ok true)
  )
)

;; ==============================================================================
;; PUBLIC FUNCTIONS - ADMINISTRATIVE
;; ==============================================================================

;; Add a trusted verifier (admin only)
(define-public (add-trusted-verifier (verifier principal))
  (let (
    (current-time (unwrap-panic (get-stacks-block-info? time stacks-block-height)))
  )
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    
    (map-set trusted-verifiers
      { verifier: verifier }
      { added-at: current-time, added-by: tx-sender, is-active: true }
    )
    
    (ok true)
  )
)

;; Toggle registration status (admin only)
(define-public (toggle-registration)
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (var-set registration-enabled (not (var-get registration-enabled)))
    (ok (var-get registration-enabled))
  )
)

;; ==============================================================================
;; READ-ONLY FUNCTIONS - STORY RETRIEVAL
;; ==============================================================================

;; Get complete story information
(define-read-only (get-story (story-id uint))
  (map-get? stories { story-id: story-id })
)

;; Get story owner information  
(define-read-only (get-story-owner (story-id uint))
  (map-get? story-owners { story-id: story-id })
)

;; Get story verifiers (implementation helper)
(define-read-only (get-story-verifiers (story-id uint))
  ;; This would need to iterate through verifications map
  ;; Simplified return for now
  (list)
)

;; Get system statistics
(define-read-only (get-system-stats)
  {
    total-stories: (var-get total-stories),
    verified-stories: (var-get total-verified-stories),
    next-story-id: (var-get next-story-id),
    registration-enabled: (var-get registration-enabled),
    contract-balance: (var-get contract-balance)
  }
)

;; Check if user has access to private story
(define-read-only (has-story-access (story-id uint) (user principal))
  (let (
    (story (map-get? stories { story-id: story-id }))
    (owner-info (map-get? story-owners { story-id: story-id }))
  )
    (match story some-story
      (if (get is-public some-story)
        true
        (or
          (is-eq user (get owner (default-to { owner: tx-sender, created-at: u0 } owner-info)))
          (is-some (map-get? story-access { story-id: story-id, accessor: user }))
        )
      )
      false
    )
  )
)

;; ==============================================================================
;; PRIVATE HELPER IMPLEMENTATIONS
;; ==============================================================================

;; Update story category count
(define-private (update-category-count (category (string-ascii 50)))
  (let (
    (existing-category (map-get? story-categories { category: category }))
  )
    (match existing-category some-cat
      (map-set story-categories
        { category: category }
        (merge some-cat { story-count: (+ (get story-count some-cat) u1) })
      )
      (map-set story-categories
        { category: category }
        { description: "User-generated category", story-count: u1 }
      )
    )
  )
)

