
(define-constant PASSING_SCORE u70)
(define-constant MAX_ATTEMPTS u5)
(define-constant PREP_MATERIAL_FEE u2500)

(define-data-var student-id-nonce uint u0)
(define-data-var exam-id-nonce uint u0)
(define-data-var total-passed uint u0)
(define-data-var total-exams-taken uint u0)

(define-map study-plans
  { id: uint }
  {
    student: principal,
    created-at: uint,
    materials-purchased: bool,
    topics-covered: uint,
    prep-hours: uint
  }
)

(define-map exam-attempts
  { id: uint }
  {
    student: principal,
    score: uint,
    attempt-number: uint,
    passed: bool,
    attempt-date: uint
  }
)

(define-map practice-exams
  { id: uint }
  {
    topic: (string-ascii 64),
    difficulty: (string-ascii 32),
    question-count: uint,
    published: bool
  }
)

(define-map tutoring-sessions
  { id: uint }
  {
    student: principal,
    tutor: principal,
    topic: (string-ascii 64),
    duration-minutes: uint,
    scheduled-for: uint,
    completed: bool
  }
)

(define-public (create-study-plan (student principal))
  (let ((study-id (var-get student-id-nonce)))
    (map-insert study-plans
      { id: study-id }
      {
        student: student,
        created-at: u0,
        materials-purchased: false,
        topics-covered: u0,
        prep-hours: u0
      }
    )
    (var-set student-id-nonce (+ study-id u1))
    (ok study-id)
  )
)

(define-public (purchase-study-materials (study-id uint))
  (match (map-get? study-plans { id: study-id })
    plan-data
      (if (is-eq (get student plan-data) tx-sender)
        (begin
          (map-set study-plans
            { id: study-id }
            (merge plan-data { materials-purchased: true })
          )
          (ok true)
        )
        (err u1)
      )
    (err u2)
  )
)

(define-public (update-study-progress (study-id uint) (topics-covered uint) (hours-studied uint))
  (match (map-get? study-plans { id: study-id })
    plan-data
      (if (is-eq (get student plan-data) tx-sender)
        (begin
          (map-set study-plans
            { id: study-id }
            (merge plan-data { topics-covered: topics-covered, prep-hours: hours-studied })
          )
          (ok true)
        )
        (err u3)
      )
    (err u4)
  )
)

(define-public (schedule-practice-exam (topic (string-ascii 64)) (difficulty (string-ascii 32)) (question-count uint))
  (let ((exam-id (var-get exam-id-nonce)))
    (map-insert practice-exams
      { id: exam-id }
      {
        topic: topic,
        difficulty: difficulty,
        question-count: question-count,
        published: true
      }
    )
    (var-set exam-id-nonce (+ exam-id u1))
    (ok exam-id)
  )
)

(define-public (submit-exam-score (student principal) (score uint))
  (if (and (>= score u0) (<= score u100))
    (let ((exam-id (var-get exam-id-nonce))
          (passed (>= score PASSING_SCORE))
          (is-first-attempt true))
      (begin
        (map-insert exam-attempts
          { id: exam-id }
          {
            student: student,
            score: score,
            attempt-number: u1,
            passed: passed,
            attempt-date: u0
          }
        )
        (if passed
          (var-set total-passed (+ (var-get total-passed) u1))
          true
        )
        (var-set total-exams-taken (+ (var-get total-exams-taken) u1))
        (var-set exam-id-nonce (+ exam-id u1))
        (ok exam-id)
      )
    )
    (err u5)
  )
)

(define-public (schedule-tutoring (student principal) (tutor principal) (topic (string-ascii 64)) (duration-minutes uint) (scheduled-for uint))
  (let ((session-id (var-get student-id-nonce)))
    (map-insert tutoring-sessions
      { id: session-id }
      {
        student: student,
        tutor: tutor,
        topic: topic,
        duration-minutes: duration-minutes,
        scheduled-for: scheduled-for,
        completed: false
      }
    )
    (var-set student-id-nonce (+ session-id u1))
    (ok session-id)
  )
)

(define-public (mark-tutoring-complete (session-id uint))
  (match (map-get? tutoring-sessions { id: session-id })
    session-data
      (if (is-eq (get tutor session-data) tx-sender)
        (begin
          (map-set tutoring-sessions
            { id: session-id }
            (merge session-data { completed: true })
          )
          (ok true)
        )
        (err u6)
      )
    (err u7)
  )
)

(define-public (get-study-plan (study-id uint))
  (match (map-get? study-plans { id: study-id })
    plan-data (ok plan-data)
    (err u8)
  )
)

(define-read-only (get-total-passed) (var-get total-passed))
(define-read-only (get-total-exams) (var-get total-exams-taken))

