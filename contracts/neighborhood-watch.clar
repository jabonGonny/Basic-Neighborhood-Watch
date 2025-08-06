;; ===========================================
;; NEIGHBORHOOD WATCH SYSTEM
;; ===========================================
;; A comprehensive community safety reporting system with incident tracking,
;; alert notifications, and trend analysis capabilities.

;; ===========================================
;; CONSTANTS & ERROR CODES
;; ===========================================

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_INCIDENT (err u101))
(define-constant ERR_INCIDENT_NOT_FOUND (err u102))
(define-constant ERR_INVALID_SEVERITY (err u103))
(define-constant ERR_ALREADY_RESOLVED (err u104))
(define-constant ERR_INVALID_COORDINATES (err u105))
(define-constant ERR_INVALID_CATEGORY (err u106))

;; Incident severity levels
(define-constant SEVERITY_LOW u1)
(define-constant SEVERITY_MEDIUM u2)
(define-constant SEVERITY_HIGH u3)
(define-constant SEVERITY_CRITICAL u4)

;; Incident categories
(define-constant CATEGORY_THEFT u1)
(define-constant CATEGORY_VANDALISM u2)
(define-constant CATEGORY_SUSPICIOUS_ACTIVITY u3)
(define-constant CATEGORY_NOISE_DISTURBANCE u4)
(define-constant CATEGORY_TRAFFIC_VIOLATION u5)
(define-constant CATEGORY_OTHER u6)

;; ===========================================
;; DATA STRUCTURES
;; ===========================================

;; Incident data structure
(define-map incidents
  { incident-id: uint }
  {
    reporter: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    category: uint,
    severity: uint,
    latitude: int,
    longitude: int,
    block-reported: uint,
    is-resolved: bool,
    resolved-by: (optional principal),
    resolved-at: (optional uint),
    upvotes: uint,
    downvotes: uint
  }
)

;; User voting tracking to prevent double voting
(define-map user-votes
  { incident-id: uint, voter: principal }
  { vote-type: (string-ascii 10) } ;; "upvote" or "downvote"
)

;; Alert subscriptions for high-severity incidents
(define-map alert-subscriptions
  { user: principal }
  {
    min-severity: uint,
    categories: (list 10 uint),
    is-active: bool
  }
)

;; Neighborhood coordinators (trusted users who can resolve incidents)
(define-map coordinators
  { coordinator: principal }
  {
    appointed-by: principal,
    appointed-at: uint,
    is-active: bool
  }
)

;; ===========================================
;; DATA VARIABLES
;; ===========================================

(define-data-var incident-counter uint u0)
(define-data-var total-incidents uint u0)
(define-data-var resolved-incidents uint u0)

;; ===========================================
;; PRIVATE FUNCTIONS
;; ===========================================

(define-private (is-valid-severity (severity uint))
  (and (>= severity SEVERITY_LOW) (<= severity SEVERITY_CRITICAL))
)

(define-private (is-valid-category (category uint))
  (and (>= category CATEGORY_THEFT) (<= category CATEGORY_OTHER))
)

(define-private (is-valid-coordinates (lat int) (lng int))
  ;; Basic coordinate validation (simplified for demo)
  (and (>= lat -90000000) (<= lat 90000000)
       (>= lng -180000000) (<= lng 180000000))
)

(define-private (is-coordinator (user principal))
  (match (map-get? coordinators { coordinator: user })
    coordinator (get is-active coordinator)
    false
  )
)

;; ===========================================
;; PUBLIC FUNCTIONS - INCIDENT MANAGEMENT
;; ===========================================

;; Submit a new incident report
(define-public (submit-incident
  (title (string-ascii 100))
  (description (string-ascii 500))
  (category uint)
  (severity uint)
  (latitude int)
  (longitude int)
)
  (let
    (
      (incident-id (+ (var-get incident-counter) u1))
      (current-block stacks-block-height)
    )
    ;; Validate inputs
    (asserts! (> (len title) u0) ERR_INVALID_INCIDENT)
    (asserts! (> (len description) u0) ERR_INVALID_INCIDENT)
    (asserts! (is-valid-severity severity) ERR_INVALID_SEVERITY)
    (asserts! (is-valid-category category) ERR_INVALID_CATEGORY)
    (asserts! (is-valid-coordinates latitude longitude) ERR_INVALID_COORDINATES)

    ;; Store incident
    (map-set incidents
      { incident-id: incident-id }
      {
        reporter: tx-sender,
        title: title,
        description: description,
        category: category,
        severity: severity,
        latitude: latitude,
        longitude: longitude,
        block-reported: current-block,
        is-resolved: false,
        resolved-by: none,
        resolved-at: none,
        upvotes: u0,
        downvotes: u0
      }
    )

    ;; Update counters
    (var-set incident-counter incident-id)
    (var-set total-incidents (+ (var-get total-incidents) u1))

    ;; Trigger alerts for high-severity incidents
    (if (>= severity SEVERITY_HIGH)
      (begin
        (print {
          event: "high-severity-alert",
          incident-id: incident-id,
          severity: severity,
          category: category,
          block: current-block
        })
        (ok incident-id)
      )
      (ok incident-id)
    )
  )
)

;; Vote on an incident (upvote/downvote for credibility)
(define-public (vote-incident (incident-id uint) (vote-type (string-ascii 10)))
  (let
    (
      (incident (unwrap! (map-get? incidents { incident-id: incident-id }) ERR_INCIDENT_NOT_FOUND))
      (existing-vote (map-get? user-votes { incident-id: incident-id, voter: tx-sender }))
    )
    ;; Check if user already voted
    (asserts! (is-none existing-vote) ERR_UNAUTHORIZED)

    ;; Validate vote type
    (asserts! (or (is-eq vote-type "upvote") (is-eq vote-type "downvote")) ERR_INVALID_INCIDENT)

    ;; Record vote
    (map-set user-votes
      { incident-id: incident-id, voter: tx-sender }
      { vote-type: vote-type }
    )

    ;; Update incident vote counts
    (if (is-eq vote-type "upvote")
      (map-set incidents
        { incident-id: incident-id }
        (merge incident { upvotes: (+ (get upvotes incident) u1) })
      )
      (map-set incidents
        { incident-id: incident-id }
        (merge incident { downvotes: (+ (get downvotes incident) u1) })
      )
    )

    (ok true)
  )
)

;; Resolve an incident (coordinators only)
(define-public (resolve-incident (incident-id uint))
  (let
    (
      (incident (unwrap! (map-get? incidents { incident-id: incident-id }) ERR_INCIDENT_NOT_FOUND))
      (current-block stacks-block-height)
    )
    ;; Check authorization
    (asserts! (or (is-coordinator tx-sender) (is-eq tx-sender CONTRACT_OWNER)) ERR_UNAUTHORIZED)

    ;; Check if already resolved
    (asserts! (not (get is-resolved incident)) ERR_ALREADY_RESOLVED)

    ;; Mark as resolved
    (map-set incidents
      { incident-id: incident-id }
      (merge incident {
        is-resolved: true,
        resolved-by: (some tx-sender),
        resolved-at: (some current-block)
      })
    )

    ;; Update resolved counter
    (var-set resolved-incidents (+ (var-get resolved-incidents) u1))

    (print {
      event: "incident-resolved",
      incident-id: incident-id,
      resolved-by: tx-sender,
      block: current-block
    })

    (ok true)
  )
)

;; ===========================================
;; PUBLIC FUNCTIONS - ALERT MANAGEMENT
;; ===========================================

;; Subscribe to alerts for specific severity and categories
(define-public (subscribe-to-alerts
  (min-severity uint)
  (categories (list 10 uint))
)
  (begin
    ;; Validate severity
    (asserts! (is-valid-severity min-severity) ERR_INVALID_SEVERITY)

    ;; Store subscription
    (map-set alert-subscriptions
      { user: tx-sender }
      {
        min-severity: min-severity,
        categories: categories,
        is-active: true
      }
    )

    (ok true)
  )
)

;; Unsubscribe from alerts
(define-public (unsubscribe-from-alerts)
  (begin
    (map-set alert-subscriptions
      { user: tx-sender }
      {
        min-severity: u1,
        categories: (list),
        is-active: false
      }
    )

    (ok true)
  )
)

;; ===========================================
;; PUBLIC FUNCTIONS - COORDINATOR MANAGEMENT
;; ===========================================

;; Appoint a neighborhood coordinator (contract owner only)
(define-public (appoint-coordinator (new-coordinator principal))
  (let
    (
      (current-block stacks-block-height)
    )
    ;; Only contract owner can appoint coordinators
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)

    ;; Appoint coordinator
    (map-set coordinators
      { coordinator: new-coordinator }
      {
        appointed-by: tx-sender,
        appointed-at: current-block,
        is-active: true
      }
    )

    (print {
      event: "coordinator-appointed",
      coordinator: new-coordinator,
      appointed-by: tx-sender,
      block: current-block
    })

    (ok true)
  )
)

;; Remove a coordinator (contract owner only)
(define-public (remove-coordinator (coordinator principal))
  (let
    (
      (existing-coordinator (unwrap! (map-get? coordinators { coordinator: coordinator }) ERR_UNAUTHORIZED))
    )
    ;; Only contract owner can remove coordinators
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)

    ;; Deactivate coordinator
    (map-set coordinators
      { coordinator: coordinator }
      (merge existing-coordinator { is-active: false })
    )

    (print {
      event: "coordinator-removed",
      coordinator: coordinator,
      removed-by: tx-sender,
      block: stacks-block-height
    })

    (ok true)
  )
)

;; ===========================================
;; READ-ONLY FUNCTIONS - DATA RETRIEVAL
;; ===========================================

;; Get incident details
(define-read-only (get-incident (incident-id uint))
  (map-get? incidents { incident-id: incident-id })
)

;; Get user's alert subscription
(define-read-only (get-alert-subscription (user principal))
  (map-get? alert-subscriptions { user: user })
)

;; Check if user is a coordinator
(define-read-only (is-user-coordinator (user principal))
  (is-coordinator user)
)

;; Get system statistics
(define-read-only (get-system-stats)
  {
    total-incidents: (var-get total-incidents),
    resolved-incidents: (var-get resolved-incidents),
    pending-incidents: (- (var-get total-incidents) (var-get resolved-incidents)),
    resolution-rate: (if (> (var-get total-incidents) u0)
                       (/ (* (var-get resolved-incidents) u100) (var-get total-incidents))
                       u0)
  }
)

;; Get incident credibility score (upvotes - downvotes)
(define-read-only (get-incident-credibility (incident-id uint))
  (match (map-get? incidents { incident-id: incident-id })
    incident (ok (- (get upvotes incident) (get downvotes incident)))
    ERR_INCIDENT_NOT_FOUND
  )
)

;; ===========================================
;; READ-ONLY FUNCTIONS - TREND ANALYSIS
;; ===========================================

;; Get incidents by category (simplified for demo)
(define-read-only (get-category-stats (category uint))
  (begin
    ;; In a full implementation, this would iterate through incidents
    ;; For now, return a placeholder structure
    {
      category: category,
      total-incidents: u0, ;; Would be calculated from actual data
      resolved-incidents: u0,
      average-severity: u0
    }
  )
)

;; Get recent incidents count (last N blocks)
(define-read-only (get-recent-incidents-count (blocks-back uint))
  (let
    (
      (current-block stacks-block-height)
      (cutoff-block (if (> current-block blocks-back)
                      (- current-block blocks-back)
                      u0))
    )
    ;; In a full implementation, this would count incidents since cutoff-block
    ;; For now, return placeholder
    u0
  )
)

;; ===========================================
;; INITIALIZATION
;; ===========================================

;; Contract initialization
(begin
  (print {
    event: "contract-initialized",
    owner: CONTRACT_OWNER,
    block: stacks-block-height
  })
)
