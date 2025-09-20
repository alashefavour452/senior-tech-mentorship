;; session-scheduling
;; Schedule and track mentorship sessions and progress

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u950))
(define-constant ERR_SESSION_NOT_FOUND (err u951))
(define-constant ERR_INVALID_TIME (err u952))

;; data vars
(define-data-var session-counter uint u0)

;; data maps
(define-map sessions
  uint
  {
    mentor: principal,
    senior: principal,
    scheduled-time: uint,
    duration: uint,
    topic: (string-ascii 50),
    status: (string-ascii 20),
    completion-notes: (string-utf8 300),
    rating: uint
  }
)

(define-map user-progress
  principal
  {
    total-sessions: uint,
    completed-skills: (list 20 (string-ascii 30)),
    current-level: uint,
    achievements: (list 10 (string-ascii 50))
  }
)

;; public functions

(define-public (schedule-session
  (mentor principal)
  (senior principal)
  (scheduled-time uint)
  (duration uint)
  (topic (string-ascii 50)))
  (let (
    (session-id (+ (var-get session-counter) u1))
  )
    (asserts! (> scheduled-time stacks-block-height) ERR_INVALID_TIME)
    
    (map-set sessions session-id {
      mentor: mentor,
      senior: senior,
      scheduled-time: scheduled-time,
      duration: duration,
      topic: topic,
      status: "scheduled",
      completion-notes: u"",
      rating: u0
    })
    
    (var-set session-counter session-id)
    (ok session-id)
  )
)

(define-public (complete-session
  (session-id uint)
  (completion-notes (string-utf8 300))
  (rating uint))
  (let (
    (session (unwrap! (map-get? sessions session-id) ERR_SESSION_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender (get mentor session)) ERR_UNAUTHORIZED)
    
    (map-set sessions session-id
      (merge session {
        status: "completed",
        completion-notes: completion-notes,
        rating: rating
      })
    )
    
    ;; Update senior progress
    (let (
      (senior (get senior session))
      (progress (default-to 
        { total-sessions: u0, completed-skills: (list), current-level: u1, achievements: (list) }
        (map-get? user-progress senior)
      ))
    )
      (map-set user-progress senior
        (merge progress {
          total-sessions: (+ (get total-sessions progress) u1)
        })
      )
    )
    
    (ok true)
  )
)

;; read only functions

(define-read-only (get-session (session-id uint))
  (map-get? sessions session-id)
)

(define-read-only (get-user-progress (user principal))
  (map-get? user-progress user)
)

(define-read-only (get-session-count)
  (var-get session-counter)
)

