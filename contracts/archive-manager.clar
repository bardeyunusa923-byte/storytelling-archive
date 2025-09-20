;; archive-manager
;; Contract for managing story archives, collections, and community features
;; Provides hierarchical organization and batch operations for storytelling archive system

;; ==============================================================================
;; CONSTANTS
;; ==============================================================================

;; Error codes for archive management operations
(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-ARCHIVE-NOT-FOUND (err u201))
(define-constant ERR-ARCHIVE-ALREADY-EXISTS (err u202))
(define-constant ERR-INVALID-ARCHIVE-NAME (err u203))
(define-constant ERR-STORY-NOT-IN-ARCHIVE (err u204))
(define-constant ERR-STORY-ALREADY-IN-ARCHIVE (err u205))
(define-constant ERR-COLLECTION-NOT-FOUND (err u206))
(define-constant ERR-INVALID-COLLECTION-DATA (err u207))
(define-constant ERR-CURATOR-NOT-FOUND (err u208))
(define-constant ERR-INVALID-RATING (err u209))
(define-constant ERR-ARCHIVE-LOCKED (err u210))

;; System configuration constants for archive management
(define-constant MAX-ARCHIVE-NAME-LENGTH u100)
(define-constant MAX-DESCRIPTION-LENGTH u500)
(define-constant MAX-STORIES-PER-ARCHIVE u1000)
(define-constant MAX-CURATORS-PER-ARCHIVE u50)
(define-constant ARCHIVE-CREATION-FEE u500000) ;; 0.5 STX
(define-constant MIN-RATING u1)
(define-constant MAX-RATING u5)

;; Contract deployer (admin)
(define-constant CONTRACT-OWNER tx-sender)

;; ==============================================================================
;; DATA STRUCTURES
;; ==============================================================================

;; Archive metadata and configuration
(define-map archives
  { archive-id: uint }
  {
    name: (string-ascii 100),
    description: (string-ascii 500),
    creator: principal,
    created-at: uint,
    is-public: bool,
    is-curated: bool,
    story-count: uint,
    curator-count: uint,
    total-views: uint,
    average-rating: uint,
    is-locked: bool,
    category-focus: (string-ascii 50),
    language-focus: (string-ascii 20),
    cultural-context: (string-ascii 100)
  }
)

;; Story to archive mappings for organization
(define-map archive-stories
  { archive-id: uint, story-id: uint }
  {
    added-at: uint,
    added-by: principal,
    position-index: uint,
    custom-notes: (string-ascii 200)
  }
)

;; Archive curators with permissions
(define-map archive-curators
  { archive-id: uint, curator: principal }
  {
    added-at: uint,
    added-by: principal,
    permissions: uint, ;; Bitmask for permissions
    is-active: bool,
    stories-curated: uint
  }
)

;; Story collections for thematic groupings
(define-map story-collections
  { collection-id: uint }
  {
    name: (string-ascii 100),
    description: (string-ascii 300),
    creator: principal,
    created-at: uint,
    story-ids: (list 100 uint),
    is-featured: bool,
    theme: (string-ascii 50),
    total-duration: uint
  }
)

;; Community ratings and feedback
(define-map story-ratings
  { story-id: uint, rater: principal }
  {
    rating: uint,
    comment: (string-ascii 200),
    rated-at: uint
  }
)

;; Featured story tracking for discovery
(define-map featured-stories
  { story-id: uint }
  {
    featured-at: uint,
    featured-by: principal,
    feature-reason: (string-ascii 200),
    feature-duration: uint
  }
)

;; Archive subscriptions for users
(define-map archive-subscriptions
  { archive-id: uint, subscriber: principal }
  {
    subscribed-at: uint,
    notification-preferences: uint
  }
)

;; Tag system for enhanced discovery
(define-map story-tags
  { story-id: uint, tag: (string-ascii 30) }
  {
    tagged-at: uint,
    tagged-by: principal,
    tag-weight: uint
  }
)

;; ==============================================================================
;; DATA VARIABLES
;; ==============================================================================

;; Global counters and system state
(define-data-var next-archive-id uint u1)
(define-data-var next-collection-id uint u1)
(define-data-var total-archives uint u0)
(define-data-var total-collections uint u0)
(define-data-var featured-stories-count uint u0)
(define-data-var archive-creation-enabled bool true)

;; ==============================================================================
;; PRIVATE HELPER FUNCTIONS
;; ==============================================================================

;; Validate archive name format and length
(define-private (is-valid-archive-name (name (string-ascii 100)))
  (and
    (> (len name) u0)
    (<= (len name) MAX-ARCHIVE-NAME-LENGTH)
    (not (is-eq name ""))
  )
)

;; Validate archive description
(define-private (is-valid-description (desc (string-ascii 500)))
  (<= (len desc) MAX-DESCRIPTION-LENGTH)
)

;; Check if caller is contract owner
(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT-OWNER)
)

;; Check if archive exists
(define-private (archive-exists (archive-id uint))
  (is-some (map-get? archives { archive-id: archive-id }))
)

;; Check if user is archive curator
(define-private (is-archive-curator (archive-id uint) (user principal))
  (let (
    (curator-info (map-get? archive-curators { archive-id: archive-id, curator: user }))
  )
    (match curator-info some-curator
      (get is-active some-curator)
      false
    )
  )
)

;; Check if user can edit archive (creator or curator)
(define-private (can-edit-archive (archive-id uint) (user principal))
  (let (
    (archive (map-get? archives { archive-id: archive-id }))
  )
    (match archive some-archive
      (or
        (is-eq user (get creator some-archive))
        (is-archive-curator archive-id user)
      )
      false
    )
  )
)

;; Validate rating value
(define-private (is-valid-rating (rating uint))
  (and
    (>= rating MIN-RATING)
    (<= rating MAX-RATING)
  )
)

;; ==============================================================================
;; PUBLIC FUNCTIONS - ARCHIVE MANAGEMENT
;; ==============================================================================

;; Create a new archive for organizing stories
(define-public (create-archive
    (name (string-ascii 100))
    (description (string-ascii 500))
    (is-public bool)
    (is-curated bool)
    (category-focus (string-ascii 50))
    (language-focus (string-ascii 20))
    (cultural-context (string-ascii 100))
  )
  (let (
    (archive-id (var-get next-archive-id))
    (current-time (unwrap-panic (get-stacks-block-info? time stacks-block-height)))
  )
    ;; Validate inputs
    (asserts! (var-get archive-creation-enabled) ERR-NOT-AUTHORIZED)
    (asserts! (is-valid-archive-name name) ERR-INVALID-ARCHIVE-NAME)
    (asserts! (is-valid-description description) ERR-INVALID-COLLECTION-DATA)
    
    ;; Process creation fee
    (try! (stx-transfer? ARCHIVE-CREATION-FEE tx-sender (as-contract tx-sender)))
    
    ;; Create archive
    (map-set archives
      { archive-id: archive-id }
      {
        name: name,
        description: description,
        creator: tx-sender,
        created-at: current-time,
        is-public: is-public,
        is-curated: is-curated,
        story-count: u0,
        curator-count: u0,
        total-views: u0,
        average-rating: u0,
        is-locked: false,
        category-focus: category-focus,
        language-focus: language-focus,
        cultural-context: cultural-context
      }
    )
    
    ;; Add creator as default curator if archive is curated
    (if is-curated
      (map-set archive-curators
        { archive-id: archive-id, curator: tx-sender }
        {
          added-at: current-time,
          added-by: tx-sender,
          permissions: u15, ;; Full permissions bitmask
          is-active: true,
          stories-curated: u0
        }
      )
      true
    )
    
    ;; Update global counters
    (var-set next-archive-id (+ archive-id u1))
    (var-set total-archives (+ (var-get total-archives) u1))
    
    (ok archive-id)
  )
)

;; Add a story to an archive
(define-public (add-story-to-archive
    (archive-id uint)
    (story-id uint)
    (custom-notes (string-ascii 200))
  )
  (let (
    (archive (unwrap! (map-get? archives { archive-id: archive-id }) ERR-ARCHIVE-NOT-FOUND))
    (current-time (unwrap-panic (get-stacks-block-info? time stacks-block-height)))
  )
    ;; Check permissions
    (asserts! (can-edit-archive archive-id tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (not (get is-locked archive)) ERR-ARCHIVE-LOCKED)
    
    ;; Check if story already in archive
    (asserts! (is-none (map-get? archive-stories { archive-id: archive-id, story-id: story-id })) 
              ERR-STORY-ALREADY-IN-ARCHIVE)
    
    ;; Check archive capacity
    (asserts! (< (get story-count archive) MAX-STORIES-PER-ARCHIVE) ERR-INVALID-COLLECTION-DATA)
    
    ;; Add story to archive
    (map-set archive-stories
      { archive-id: archive-id, story-id: story-id }
      {
        added-at: current-time,
        added-by: tx-sender,
        position-index: (get story-count archive),
        custom-notes: custom-notes
      }
    )
    
    ;; Update archive story count
    (map-set archives
      { archive-id: archive-id }
      (merge archive { story-count: (+ (get story-count archive) u1) })
    )
    
    (ok true)
  )
)

;; Create a story collection for thematic grouping
(define-public (create-story-collection
    (name (string-ascii 100))
    (description (string-ascii 300))
    (story-ids (list 100 uint))
    (theme (string-ascii 50))
  )
  (let (
    (collection-id (var-get next-collection-id))
    (current-time (unwrap-panic (get-stacks-block-info? time stacks-block-height)))
    (total-duration (calculate-collection-duration story-ids))
  )
    ;; Validate inputs
    (asserts! (is-valid-archive-name name) ERR-INVALID-COLLECTION-DATA)
    (asserts! (> (len story-ids) u0) ERR-INVALID-COLLECTION-DATA)
    
    ;; Create collection
    (map-set story-collections
      { collection-id: collection-id }
      {
        name: name,
        description: description,
        creator: tx-sender,
        created-at: current-time,
        story-ids: story-ids,
        is-featured: false,
        theme: theme,
        total-duration: total-duration
      }
    )
    
    ;; Update global counters
    (var-set next-collection-id (+ collection-id u1))
    (var-set total-collections (+ (var-get total-collections) u1))
    
    (ok collection-id)
  )
)

;; Add a curator to an archive
(define-public (add-archive-curator
    (archive-id uint)
    (curator principal)
    (permissions uint)
  )
  (let (
    (archive (unwrap! (map-get? archives { archive-id: archive-id }) ERR-ARCHIVE-NOT-FOUND))
    (current-time (unwrap-panic (get-stacks-block-info? time stacks-block-height)))
  )
    ;; Only archive creator can add curators
    (asserts! (is-eq tx-sender (get creator archive)) ERR-NOT-AUTHORIZED)
    (asserts! (< (get curator-count archive) MAX-CURATORS-PER-ARCHIVE) ERR-INVALID-COLLECTION-DATA)
    
    ;; Add curator
    (map-set archive-curators
      { archive-id: archive-id, curator: curator }
      {
        added-at: current-time,
        added-by: tx-sender,
        permissions: permissions,
        is-active: true,
        stories-curated: u0
      }
    )
    
    ;; Update curator count
    (map-set archives
      { archive-id: archive-id }
      (merge archive { curator-count: (+ (get curator-count archive) u1) })
    )
    
    (ok true)
  )
)

;; Rate a story in the community system
(define-public (rate-story
    (story-id uint)
    (rating uint)
    (comment (string-ascii 200))
  )
  (let (
    (current-time (unwrap-panic (get-stacks-block-info? time stacks-block-height)))
  )
    ;; Validate rating
    (asserts! (is-valid-rating rating) ERR-INVALID-RATING)
    
    ;; Store rating
    (map-set story-ratings
      { story-id: story-id, rater: tx-sender }
      {
        rating: rating,
        comment: comment,
        rated-at: current-time
      }
    )
    
    (ok true)
  )
)

;; ==============================================================================
;; PUBLIC FUNCTIONS - ADMINISTRATIVE
;; ==============================================================================

;; Feature a story (admin only)
(define-public (feature-story
    (story-id uint)
    (feature-reason (string-ascii 200))
    (feature-duration uint)
  )
  (let (
    (current-time (unwrap-panic (get-stacks-block-info? time stacks-block-height)))
  )
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    
    (map-set featured-stories
      { story-id: story-id }
      {
        featured-at: current-time,
        featured-by: tx-sender,
        feature-reason: feature-reason,
        feature-duration: feature-duration
      }
    )
    
    (var-set featured-stories-count (+ (var-get featured-stories-count) u1))
    (ok true)
  )
)

;; Toggle archive creation status (admin only)
(define-public (toggle-archive-creation)
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (var-set archive-creation-enabled (not (var-get archive-creation-enabled)))
    (ok (var-get archive-creation-enabled))
  )
)

;; ==============================================================================
;; READ-ONLY FUNCTIONS - ARCHIVE RETRIEVAL
;; ==============================================================================

;; Get complete archive information
(define-read-only (get-archive (archive-id uint))
  (map-get? archives { archive-id: archive-id })
)

;; Get stories in an archive
(define-read-only (get-archive-story (archive-id uint) (story-id uint))
  (map-get? archive-stories { archive-id: archive-id, story-id: story-id })
)

;; Get story collection information
(define-read-only (get-story-collection (collection-id uint))
  (map-get? story-collections { collection-id: collection-id })
)

;; Get story rating by user
(define-read-only (get-story-rating (story-id uint) (rater principal))
  (map-get? story-ratings { story-id: story-id, rater: rater })
)

;; Get archive system statistics
(define-read-only (get-archive-stats)
  {
    total-archives: (var-get total-archives),
    total-collections: (var-get total-collections),
    featured-stories: (var-get featured-stories-count),
    next-archive-id: (var-get next-archive-id),
    archive-creation-enabled: (var-get archive-creation-enabled)
  }
)

;; Check if story is featured
(define-read-only (is-story-featured (story-id uint))
  (let (
    (featured-info (map-get? featured-stories { story-id: story-id }))
    (current-time (unwrap-panic (get-stacks-block-info? time stacks-block-height)))
  )
    (match featured-info some-feature
      (let (
        (feature-end (+ (get featured-at some-feature) (get feature-duration some-feature)))
      )
        (<= current-time feature-end)
      )
      false
    )
  )
)

;; ==============================================================================
;; PRIVATE HELPER IMPLEMENTATIONS
;; ==============================================================================

;; Calculate total duration for a collection of stories
(define-private (calculate-collection-duration (story-ids (list 100 uint)))
  ;; Simplified implementation - in real scenario would lookup each story's duration
  ;; For now, return estimated duration based on count
  (* (len story-ids) u15) ;; Assume 15 minutes average per story
)

