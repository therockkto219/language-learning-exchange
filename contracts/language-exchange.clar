;; Language Learning Exchange Smart Contract
;; A cultural education platform for language learners with conversation partner matching,
;; progress tracking, cultural exchange, and proficiency certification.

;; Error codes
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-ALREADY-EXISTS (err u409))
(define-constant ERR-INVALID-INPUT (err u400))
(define-constant ERR-INSUFFICIENT-FUNDS (err u402))

;; Data maps
(define-map learners 
  { learner: principal }
  { 
    native-language: (string-ascii 50),
    target-languages: (list 5 (string-ascii 50)),
    proficiency-level: uint,
    cultural-interests: (list 10 (string-ascii 100)),
    is-active: bool,
    created-at: uint,
    rating: uint,
    total-sessions: uint
  }
)

(define-map matches
  { match-id: uint }
  {
    learner1: principal,
    learner2: principal,
    shared-language: (string-ascii 50),
    status: (string-ascii 20),
    created-at: uint,
    session-count: uint
  }
)

(define-map learning-sessions
  { session-id: uint }
  {
    match-id: uint,
    participants: (list 2 principal),
    duration-minutes: uint,
    rating1: uint,
    rating2: uint,
    cultural-topics: (list 5 (string-ascii 100)),
    completed-at: uint,
    verified: bool
  }
)

(define-map certifications
  { cert-id: uint }
  {
    learner: principal,
    language: (string-ascii 50),
    proficiency-level: uint,
    total-hours: uint,
    cultural-knowledge-score: uint,
    issued-at: uint,
    issuer: principal
  }
)

;; Data variables
(define-data-var next-match-id uint u1)
(define-data-var next-session-id uint u1)
(define-data-var next-cert-id uint u1)
(define-data-var contract-owner principal tx-sender)

;; Public functions

;; Register as a language learner
(define-public (register-learner 
    (native-language (string-ascii 50))
    (target-languages (list 5 (string-ascii 50)))
    (proficiency-level uint)
    (cultural-interests (list 10 (string-ascii 100)))
  )
  (begin
    (asserts! (is-none (map-get? learners { learner: tx-sender })) ERR-ALREADY-EXISTS)
    (asserts! (and (> (len native-language) u0) (<= (len native-language) u50)) ERR-INVALID-INPUT)
    (asserts! (and (>= proficiency-level u1) (<= proficiency-level u10)) ERR-INVALID-INPUT)
    
    (ok (map-set learners
      { learner: tx-sender }
      {
        native-language: native-language,
        target-languages: target-languages,
        proficiency-level: proficiency-level,
        cultural-interests: cultural-interests,
        is-active: true,
        created-at: stacks-block-height,
        rating: u5,
        total-sessions: u0
      }
    ))
  )
)

;; Create a match between two learners
(define-public (create-match 
    (learner1 principal)
    (learner2 principal)
    (shared-language (string-ascii 50))
  )
  (let (
    (match-id (var-get next-match-id))
  )
    (asserts! (is-some (map-get? learners { learner: learner1 })) ERR-NOT-FOUND)
    (asserts! (is-some (map-get? learners { learner: learner2 })) ERR-NOT-FOUND)
    (asserts! (not (is-eq learner1 learner2)) ERR-INVALID-INPUT)
    (asserts! (> (len shared-language) u0) ERR-INVALID-INPUT)
    
    (map-set matches
      { match-id: match-id }
      {
        learner1: learner1,
        learner2: learner2,
        shared-language: shared-language,
        status: "active",
        created-at: stacks-block-height,
        session-count: u0
      }
    )
    
    (var-set next-match-id (+ match-id u1))
    (ok match-id)
  )
)

;; Record a learning session
(define-public (record-session
    (match-id uint)
    (duration-minutes uint)
    (rating1 uint)
    (rating2 uint)
    (cultural-topics (list 5 (string-ascii 100)))
  )
  (let (
    (session-id (var-get next-session-id))
    (match-data (unwrap! (map-get? matches { match-id: match-id }) ERR-NOT-FOUND))
  )
    (asserts! (or (is-eq tx-sender (get learner1 match-data)) 
                  (is-eq tx-sender (get learner2 match-data))) ERR-UNAUTHORIZED)
    (asserts! (> duration-minutes u0) ERR-INVALID-INPUT)
    (asserts! (and (>= rating1 u1) (<= rating1 u10)) ERR-INVALID-INPUT)
    (asserts! (and (>= rating2 u1) (<= rating2 u10)) ERR-INVALID-INPUT)
    
    ;; Record the session
    (map-set learning-sessions
      { session-id: session-id }
      {
        match-id: match-id,
        participants: (list (get learner1 match-data) (get learner2 match-data)),
        duration-minutes: duration-minutes,
        rating1: rating1,
        rating2: rating2,
        cultural-topics: cultural-topics,
        completed-at: stacks-block-height,
        verified: false
      }
    )
    
    ;; Update match session count
    (map-set matches
      { match-id: match-id }
      (merge match-data { session-count: (+ (get session-count match-data) u1) })
    )
    
    ;; Update learner session counts
    (update-learner-stats (get learner1 match-data))
    (update-learner-stats (get learner2 match-data))
    
    (var-set next-session-id (+ session-id u1))
    (ok session-id)
  )
)

;; Issue proficiency certification
(define-public (issue-certification
    (learner principal)
    (language (string-ascii 50))
    (proficiency-level uint)
    (total-hours uint)
    (cultural-knowledge-score uint)
  )
  (let (
    (cert-id (var-get next-cert-id))
  )
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
    (asserts! (is-some (map-get? learners { learner: learner })) ERR-NOT-FOUND)
    (asserts! (and (>= proficiency-level u1) (<= proficiency-level u10)) ERR-INVALID-INPUT)
    (asserts! (and (>= cultural-knowledge-score u0) (<= cultural-knowledge-score u100)) ERR-INVALID-INPUT)
    
    (map-set certifications
      { cert-id: cert-id }
      {
        learner: learner,
        language: language,
        proficiency-level: proficiency-level,
        total-hours: total-hours,
        cultural-knowledge-score: cultural-knowledge-score,
        issued-at: stacks-block-height,
        issuer: tx-sender
      }
    )
    
    (var-set next-cert-id (+ cert-id u1))
    (ok cert-id)
  )
)

;; Update learner active status
(define-public (update-learner-status (is-active bool))
  (let (
    (learner-data (unwrap! (map-get? learners { learner: tx-sender }) ERR-NOT-FOUND))
  )
    (ok (map-set learners
      { learner: tx-sender }
      (merge learner-data { is-active: is-active })
    ))
  )
)

;; Private functions

;; Update learner statistics after a session
(define-private (update-learner-stats (learner principal))
  (let (
    (learner-data (unwrap-panic (map-get? learners { learner: learner })))
  )
    (map-set learners
      { learner: learner }
      (merge learner-data { 
        total-sessions: (+ (get total-sessions learner-data) u1)
      })
    )
  )
)

;; Read-only functions

;; Get learner profile
(define-read-only (get-learner (learner principal))
  (map-get? learners { learner: learner })
)

;; Get match details
(define-read-only (get-match (match-id uint))
  (map-get? matches { match-id: match-id })
)

;; Get session details
(define-read-only (get-session (session-id uint))
  (map-get? learning-sessions { session-id: session-id })
)

;; Get certification details
(define-read-only (get-certification (cert-id uint))
  (map-get? certifications { cert-id: cert-id })
)

;; Get total active learners count (simplified implementation)
(define-read-only (get-total-learners)
  (var-get next-match-id)
)

;; Get contract statistics
(define-read-only (get-contract-stats)
  {
    total-matches: (- (var-get next-match-id) u1),
    total-sessions: (- (var-get next-session-id) u1),
    total-certifications: (- (var-get next-cert-id) u1)
  }
)


;; title: language-exchange
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

