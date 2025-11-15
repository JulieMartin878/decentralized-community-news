;; Local News Coordinator
;; Community-driven hyperlocal journalism platform

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-status (err u104))
(define-constant err-insufficient-reputation (err u105))

;; Content status
(define-constant status-pending u1)
(define-constant status-verified u2)
(define-constant status-disputed u3)
(define-constant status-removed u4)

;; Data Variables
(define-data-var story-id-nonce uint u0)
(define-data-var journalist-id-nonce uint u0)
(define-data-var event-id-nonce uint u0)
(define-data-var fact-check-id-nonce uint u0)
(define-data-var total-stories uint u0)
(define-data-var total-journalists uint u0)
(define-data-var total-fact-checks uint u0)

;; Data Maps

;; Journalist registry
(define-map journalists
  { journalist: principal }
  {
    journalist-id: uint,
    registered-at: uint,
    bio: (string-ascii 500),
    reputation-score: uint,
    total-stories: uint,
    verified-stories: uint,
    is-verified: bool,
    specialization: (string-ascii 100)
  }
)

;; News stories
(define-map news-stories
  { story-id: uint }
  {
    journalist: principal,
    headline: (string-ascii 200),
    content-hash: (string-ascii 64),
    category: (string-ascii 50),
    location: (string-ascii 100),
    published-at: uint,
    status: uint,
    verification-count: uint,
    dispute-count: uint,
    view-count: uint
  }
)

;; Fact-checking records
(define-map fact-checks
  { fact-check-id: uint }
  {
    story-id: uint,
    checker: principal,
    checked-at: uint,
    is-accurate: bool,
    evidence-hash: (string-ascii 64),
    notes: (string-ascii 500)
  }
)

;; Story verifications
(define-map story-verifications
  { story-id: uint, verifier: principal }
  {
    verified-at: uint,
    confidence-level: uint,
    notes: (string-ascii 300)
  }
)

;; Community events
(define-map local-events
  { event-id: uint }
  {
    organizer: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    location: (string-ascii 100),
    scheduled-at: uint,
    category: (string-ascii 50),
    is-featured: bool
  }
)

;; Moderation reports
(define-map moderation-reports
  { story-id: uint, reporter: principal }
  {
    reported-at: uint,
    reason: (string-ascii 200),
    status: (string-ascii 50)
  }
)

;; Discussion threads
(define-map story-comments
  { story-id: uint, commenter: principal, comment-id: uint }
  {
    posted-at: uint,
    comment-text: (string-ascii 500),
    upvotes: uint,
    is-flagged: bool
  }
)

;; Journalist reputation tracking
(define-map reputation-history
  { journalist: principal, timestamp: uint }
  {
    action-type: (string-ascii 50),
    score-change: int,
    reason: (string-ascii 200)
  }
)

;; Read-only functions

(define-read-only (get-journalist (journalist principal))
  (map-get? journalists { journalist: journalist })
)

(define-read-only (get-story (story-id uint))
  (map-get? news-stories { story-id: story-id })
)

(define-read-only (get-fact-check (fact-check-id uint))
  (map-get? fact-checks { fact-check-id: fact-check-id })
)

(define-read-only (get-story-verification (story-id uint) (verifier principal))
  (map-get? story-verifications { story-id: story-id, verifier: verifier })
)

(define-read-only (get-local-event (event-id uint))
  (map-get? local-events { event-id: event-id })
)

(define-read-only (get-moderation-report (story-id uint) (reporter principal))
  (map-get? moderation-reports { story-id: story-id, reporter: reporter })
)

(define-read-only (get-total-stories)
  (var-get total-stories)
)

(define-read-only (get-total-journalists)
  (var-get total-journalists)
)

(define-read-only (get-total-fact-checks)
  (var-get total-fact-checks)
)

;; Public functions

;; Register as journalist
(define-public (register-journalist (bio (string-ascii 500)) (specialization (string-ascii 100)))
  (let
    (
      (new-id (+ (var-get journalist-id-nonce) u1))
    )
    (asserts! (is-none (map-get? journalists { journalist: tx-sender })) err-already-exists)
    (map-set journalists
      { journalist: tx-sender }
      {
        journalist-id: new-id,
        registered-at: stacks-block-height,
        bio: bio,
        reputation-score: u100,
        total-stories: u0,
        verified-stories: u0,
        is-verified: false,
        specialization: specialization
      }
    )
    (var-set journalist-id-nonce new-id)
    (var-set total-journalists (+ (var-get total-journalists) u1))
    (ok new-id)
  )
)

;; Publish news story
(define-public (publish-story (headline (string-ascii 200)) (content-hash (string-ascii 64)) 
                               (category (string-ascii 50)) (location (string-ascii 100)))
  (let
    (
      (new-id (+ (var-get story-id-nonce) u1))
      (journalist-info (unwrap! (map-get? journalists { journalist: tx-sender }) err-not-found))
    )
    (map-set news-stories
      { story-id: new-id }
      {
        journalist: tx-sender,
        headline: headline,
        content-hash: content-hash,
        category: category,
        location: location,
        published-at: stacks-block-height,
        status: status-pending,
        verification-count: u0,
        dispute-count: u0,
        view-count: u0
      }
    )
    (map-set journalists
      { journalist: tx-sender }
      (merge journalist-info { total-stories: (+ (get total-stories journalist-info) u1) })
    )
    (var-set story-id-nonce new-id)
    (var-set total-stories (+ (var-get total-stories) u1))
    (ok new-id)
  )
)

;; Submit fact-check
(define-public (submit-fact-check (story-id uint) (is-accurate bool) (evidence-hash (string-ascii 64)) (notes (string-ascii 500)))
  (let
    (
      (new-id (+ (var-get fact-check-id-nonce) u1))
      (story-info (unwrap! (map-get? news-stories { story-id: story-id }) err-not-found))
      (journalist-info (unwrap! (map-get? journalists { journalist: tx-sender }) err-not-found))
    )
    (asserts! (>= (get reputation-score journalist-info) u50) err-insufficient-reputation)
    (map-set fact-checks
      { fact-check-id: new-id }
      {
        story-id: story-id,
        checker: tx-sender,
        checked-at: stacks-block-height,
        is-accurate: is-accurate,
        evidence-hash: evidence-hash,
        notes: notes
      }
    )
    (var-set fact-check-id-nonce new-id)
    (var-set total-fact-checks (+ (var-get total-fact-checks) u1))
    (ok new-id)
  )
)

;; Verify story
(define-public (verify-story (story-id uint) (confidence-level uint) (notes (string-ascii 300)))
  (let
    (
      (story-info (unwrap! (map-get? news-stories { story-id: story-id }) err-not-found))
      (journalist-info (unwrap! (map-get? journalists { journalist: tx-sender }) err-not-found))
    )
    (asserts! (is-none (map-get? story-verifications { story-id: story-id, verifier: tx-sender })) err-already-exists)
    (asserts! (>= (get reputation-score journalist-info) u75) err-insufficient-reputation)
    (map-set story-verifications
      { story-id: story-id, verifier: tx-sender }
      {
        verified-at: stacks-block-height,
        confidence-level: confidence-level,
        notes: notes
      }
    )
    (map-set news-stories
      { story-id: story-id }
      (merge story-info { 
        verification-count: (+ (get verification-count story-info) u1),
        status: (if (>= (+ (get verification-count story-info) u1) u3) status-verified (get status story-info))
      })
    )
    (ok true)
  )
)

;; Create local event
(define-public (create-event (title (string-ascii 100)) (description (string-ascii 500)) 
                             (location (string-ascii 100)) (scheduled-at uint) (category (string-ascii 50)))
  (let
    (
      (new-id (+ (var-get event-id-nonce) u1))
    )
    (map-set local-events
      { event-id: new-id }
      {
        organizer: tx-sender,
        title: title,
        description: description,
        location: location,
        scheduled-at: scheduled-at,
        category: category,
        is-featured: false
      }
    )
    (var-set event-id-nonce new-id)
    (ok new-id)
  )
)

;; Report story for moderation
(define-public (report-story (story-id uint) (reason (string-ascii 200)))
  (let
    (
      (story-info (unwrap! (map-get? news-stories { story-id: story-id }) err-not-found))
    )
    (asserts! (is-none (map-get? moderation-reports { story-id: story-id, reporter: tx-sender })) err-already-exists)
    (map-set moderation-reports
      { story-id: story-id, reporter: tx-sender }
      {
        reported-at: stacks-block-height,
        reason: reason,
        status: "pending"
      }
    )
    (map-set news-stories
      { story-id: story-id }
      (merge story-info { dispute-count: (+ (get dispute-count story-info) u1) })
    )
    (ok true)
  )
)

;; Update story view count
(define-public (increment-views (story-id uint))
  (let
    (
      (story-info (unwrap! (map-get? news-stories { story-id: story-id }) err-not-found))
    )
    (map-set news-stories
      { story-id: story-id }
      (merge story-info { view-count: (+ (get view-count story-info) u1) })
    )
    (ok true)
  )
)

;; Update journalist reputation
(define-public (update-reputation (journalist principal) (score-change int) (reason (string-ascii 200)))
  (let
    (
      (journalist-info (unwrap! (map-get? journalists { journalist: journalist }) err-not-found))
      (current-score (get reputation-score journalist-info))
      (new-score (if (< score-change 0)
                    (if (> (to-uint (- 0 score-change)) current-score) u0 (- current-score (to-uint (- 0 score-change))))
                    (+ current-score (to-uint score-change))))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set journalists
      { journalist: journalist }
      (merge journalist-info { reputation-score: new-score })
    )
    (ok true)
  )
)

;; Verify journalist
(define-public (verify-journalist (journalist principal))
  (let
    (
      (journalist-info (unwrap! (map-get? journalists { journalist: journalist }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set journalists
      { journalist: journalist }
      (merge journalist-info { is-verified: true })
    )
    (ok true)
  )
)

;; Update story status
(define-public (update-story-status (story-id uint) (new-status uint))
  (let
    (
      (story-info (unwrap! (map-get? news-stories { story-id: story-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set news-stories
      { story-id: story-id }
      (merge story-info { status: new-status })
    )
    (ok true)
  )
)

