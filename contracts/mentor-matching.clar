;; mentor-matching
;; Match tech-savvy youth with seniors seeking digital literacy

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u900))
(define-constant ERR_USER_NOT_FOUND (err u901))
(define-constant ERR_INVALID_DATA (err u902))
(define-constant ERR_ALREADY_MATCHED (err u903))
(define-constant ERR_INSUFFICIENT_SKILLS (err u904))

;; data vars
(define-data-var mentor-count uint u0)
(define-data-var senior-count uint u0)
(define-data-var match-count uint u0)

;; data maps
(define-map mentors
  principal
  {
    name: (string-utf8 100),
    age: uint,
    skills: (list 10 (string-ascii 30)),
    experience-level: uint, ;; 1-5 scale
    availability: (list 7 bool), ;; days of week
    preferred-age-range: { min: uint, max: uint },
    languages: (list 5 (string-ascii 20)),
    bio: (string-utf8 300),
    active: bool,
    total-mentees: uint,
    rating: uint,
    verified: bool
  }
)

(define-map seniors
  principal
  {
    name: (string-utf8 100),
    age: uint,
    learning-goals: (list 10 (string-ascii 30)),
    tech-comfort-level: uint, ;; 1-5 scale
    preferred-schedule: (list 7 bool),
    languages: (list 5 (string-ascii 20)),
    special-needs: (string-utf8 200),
    active: bool,
    current-mentor: (optional principal),
    completed-sessions: uint,
    progress-score: uint
  }
)

(define-map mentor-matches
  uint
  {
    mentor: principal,
    senior: principal,
    match-date: uint,
    compatibility-score: uint,
    status: (string-ascii 20), ;; active, paused, completed
    total-sessions: uint,
    mutual-rating: uint,
    notes: (string-utf8 300)
  }
)

(define-map skill-categories
  (string-ascii 30)
  {
    description: (string-utf8 200),
    difficulty-level: uint,
    estimated-hours: uint,
    prerequisites: (list 3 (string-ascii 30))
  }
)

(define-map mentor-reviews
  { mentor: principal, reviewer: principal }
  {
    rating: uint,
    review: (string-utf8 300),
    skills-taught: (list 5 (string-ascii 30)),
    timestamp: uint
  }
)

;; public functions

;; Register as mentor
(define-public (register-mentor
  (name (string-utf8 100))
  (age uint)
  (skills (list 10 (string-ascii 30)))
  (experience-level uint)
  (availability (list 7 bool))
  (preferred-age-range { min: uint, max: uint })
  (languages (list 5 (string-ascii 20)))
  (bio (string-utf8 300)))
  (begin
    (asserts! (> (len name) u0) ERR_INVALID_DATA)
    (asserts! (and (>= age u13) (<= age u25)) ERR_INVALID_DATA) ;; Youth mentors
    (asserts! (> (len skills) u0) ERR_INVALID_DATA)
    (asserts! (and (>= experience-level u1) (<= experience-level u5)) ERR_INVALID_DATA)
    
    (map-set mentors tx-sender {
      name: name,
      age: age,
      skills: skills,
      experience-level: experience-level,
      availability: availability,
      preferred-age-range: preferred-age-range,
      languages: languages,
      bio: bio,
      active: true,
      total-mentees: u0,
      rating: u0,
      verified: false
    })
    
    (var-set mentor-count (+ (var-get mentor-count) u1))
    (ok true)
  )
)

;; Register as senior learner
(define-public (register-senior
  (name (string-utf8 100))
  (age uint)
  (learning-goals (list 10 (string-ascii 30)))
  (tech-comfort-level uint)
  (preferred-schedule (list 7 bool))
  (languages (list 5 (string-ascii 20)))
  (special-needs (string-utf8 200)))
  (begin
    (asserts! (> (len name) u0) ERR_INVALID_DATA)
    (asserts! (>= age u50) ERR_INVALID_DATA) ;; Seniors 50+
    (asserts! (> (len learning-goals) u0) ERR_INVALID_DATA)
    (asserts! (and (>= tech-comfort-level u1) (<= tech-comfort-level u5)) ERR_INVALID_DATA)
    
    (map-set seniors tx-sender {
      name: name,
      age: age,
      learning-goals: learning-goals,
      tech-comfort-level: tech-comfort-level,
      preferred-schedule: preferred-schedule,
      languages: languages,
      special-needs: special-needs,
      active: true,
      current-mentor: none,
      completed-sessions: u0,
      progress-score: u0
    })
    
    (var-set senior-count (+ (var-get senior-count) u1))
    (ok true)
  )
)

;; Create a mentorship match
(define-public (create-match
  (mentor principal)
  (senior principal)
  (compatibility-score uint))
  (let (
    (match-id (+ (var-get match-count) u1))
    (mentor-profile (unwrap! (map-get? mentors mentor) ERR_USER_NOT_FOUND))
    (senior-profile (unwrap! (map-get? seniors senior) ERR_USER_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED) ;; In real system would allow matching algorithm
    (asserts! (get active mentor-profile) ERR_INVALID_DATA)
    (asserts! (get active senior-profile) ERR_INVALID_DATA)
    (asserts! (is-none (get current-mentor senior-profile)) ERR_ALREADY_MATCHED)
    (asserts! (and (>= compatibility-score u1) (<= compatibility-score u100)) ERR_INVALID_DATA)
    
    ;; Create the match
    (map-set mentor-matches match-id {
      mentor: mentor,
      senior: senior,
      match-date: stacks-block-height,
      compatibility-score: compatibility-score,
      status: "active",
      total-sessions: u0,
      mutual-rating: u0,
      notes: u""
    })
    
    ;; Update senior's current mentor
    (map-set seniors senior
      (merge senior-profile { current-mentor: (some mentor) })
    )
    
    ;; Update mentor's mentee count
    (map-set mentors mentor
      (merge mentor-profile { total-mentees: (+ (get total-mentees mentor-profile) u1) })
    )
    
    (var-set match-count match-id)
    (ok match-id)
  )
)

;; Rate mentor after sessions
(define-public (rate-mentor
  (mentor principal)
  (rating uint)
  (review (string-utf8 300))
  (skills-taught (list 5 (string-ascii 30))))
  (let (
    (senior-profile (unwrap! (map-get? seniors tx-sender) ERR_USER_NOT_FOUND))
  )
    (asserts! (and (>= rating u1) (<= rating u5)) ERR_INVALID_DATA)
    (asserts! (is-eq (get current-mentor senior-profile) (some mentor)) ERR_UNAUTHORIZED)
    
    ;; Record the review
    (map-set mentor-reviews
      { mentor: mentor, reviewer: tx-sender }
      {
        rating: rating,
        review: review,
        skills-taught: skills-taught,
        timestamp: stacks-block-height
      }
    )
    
    ;; Update mentor's overall rating (simplified average)
    (let (
      (mentor-profile (unwrap-panic (map-get? mentors mentor)))
      (current-rating (get rating mentor-profile))
      (new-rating (if (is-eq current-rating u0) rating (/ (+ current-rating rating) u2)))
    )
      (map-set mentors mentor
        (merge mentor-profile { rating: new-rating })
      )
    )
    
    (ok true)
  )
)

;; Verify mentor credentials
(define-public (verify-mentor (mentor principal))
  (let (
    (mentor-profile (unwrap! (map-get? mentors mentor) ERR_USER_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    
    (map-set mentors mentor
      (merge mentor-profile { verified: true })
    )
    
    (ok true)
  )
)

;; Add skill category
(define-public (add-skill-category
  (skill-name (string-ascii 30))
  (description (string-utf8 200))
  (difficulty-level uint)
  (estimated-hours uint)
  (prerequisites (list 3 (string-ascii 30))))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (and (>= difficulty-level u1) (<= difficulty-level u5)) ERR_INVALID_DATA)
    
    (map-set skill-categories skill-name {
      description: description,
      difficulty-level: difficulty-level,
      estimated-hours: estimated-hours,
      prerequisites: prerequisites
    })
    
    (ok true)
  )
)

;; Update match status
(define-public (update-match-status
  (match-id uint)
  (new-status (string-ascii 20))
  (notes (string-utf8 300)))
  (let (
    (match-data (unwrap! (map-get? mentor-matches match-id) ERR_USER_NOT_FOUND))
  )
    (asserts! 
      (or 
        (is-eq tx-sender (get mentor match-data))
        (is-eq tx-sender (get senior match-data))
        (is-eq tx-sender CONTRACT_OWNER)
      )
      ERR_UNAUTHORIZED
    )
    
    (map-set mentor-matches match-id
      (merge match-data {
        status: new-status,
        notes: notes
      })
    )
    
    ;; If completing match, update senior's mentor status
    (if (is-eq new-status "completed")
      (let (
        (senior (get senior match-data))
        (senior-profile (unwrap-panic (map-get? seniors senior)))
      )
        (map-set seniors senior
          (merge senior-profile { current-mentor: none })
        )
      )
      true
    )
    
    (ok true)
  )
)

;; read only functions

(define-read-only (get-mentor (mentor principal))
  (map-get? mentors mentor)
)

(define-read-only (get-senior (senior principal))
  (map-get? seniors senior)
)

(define-read-only (get-match (match-id uint))
  (map-get? mentor-matches match-id)
)

(define-read-only (get-skill-category (skill-name (string-ascii 30)))
  (map-get? skill-categories skill-name)
)

(define-read-only (get-mentor-review (mentor principal) (reviewer principal))
  (map-get? mentor-reviews { mentor: mentor, reviewer: reviewer })
)

(define-read-only (get-mentor-count)
  (var-get mentor-count)
)

(define-read-only (get-senior-count)
  (var-get senior-count)
)

(define-read-only (get-match-count)
  (var-get match-count)
)

(define-read-only (is-mentor-available (mentor principal))
  (match (map-get? mentors mentor)
    mentor-data
      (and
        (get active mentor-data)
        (get verified mentor-data)
      )
    false
  )
)

;; private functions

(define-private (calculate-compatibility-score (mentor principal) (senior principal))
  ;; Simplified compatibility calculation
  ;; In real implementation would analyze skills, languages, availability overlap
  u75 ;; Default compatibility score
)

(define-private (is-valid-skill (skill (string-ascii 30)))
  (or
    (is-eq skill "basic-computer")
    (is-eq skill "internet-browsing")
    (is-eq skill "email")
    (is-eq skill "social-media")
    (is-eq skill "video-calling")
    (is-eq skill "smartphone-basics")
    (is-eq skill "online-banking")
    (is-eq skill "streaming-media")
    (is-eq skill "photo-sharing")
    (is-eq skill "online-shopping")
  )
)

