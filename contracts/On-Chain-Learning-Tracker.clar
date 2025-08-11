(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-input (err u104))
(define-constant err-course-not-active (err u105))
(define-constant err-already-enrolled (err u106))
(define-constant err-not-enrolled (err u107))
(define-constant err-assessment-not-found (err u108))
(define-constant err-already-completed (err u109))

(define-constant err-review-not-found (err u111))
(define-constant err-cannot-review-self (err u112))
(define-constant err-already-reviewed (err u113))
(define-constant err-insufficient-reviewers (err u114))
(define-constant min-reviews-required u3)
(define-constant reviewer-reward-points u5)


(define-constant err-streak-not-found (err u110))
(define-constant blocks-per-day u144)
(define-constant max-streak-multiplier u5)

(define-non-fungible-token course-certificate uint)
(define-fungible-token learning-points)

(define-data-var next-course-id uint u1)
(define-data-var next-certificate-id uint u1)

(define-map courses
  uint
  {
    title: (string-ascii 100),
    instructor: principal,
    description: (string-ascii 500),
    duration-blocks: uint,
    reward-points: uint,
    certificate-reward: bool,
    is-active: bool,
    created-at: uint
  }
)

(define-map course-enrollments
  { course-id: uint, student: principal }
  {
    enrolled-at: uint,
    completed-at: (optional uint),
    progress: uint,
    is-completed: bool
  }
)

(define-map assessments
  { course-id: uint, assessment-id: uint }
  {
    title: (string-ascii 100),
    passing-score: uint,
    max-attempts: uint,
    is-active: bool
  }
)

(define-map assessment-attempts
  { course-id: uint, assessment-id: uint, student: principal }
  {
    attempts: uint,
    best-score: uint,
    last-attempt: uint,
    passed: bool
  }
)

(define-map student-profiles
  principal
  {
    total-courses: uint,
    total-points: uint,
    certificates-earned: uint,
    joined-at: uint
  }
)

(define-map certificate-metadata
  uint
  {
    course-id: uint,
    student: principal,
    issued-at: uint,
    final-score: uint
  }
)

(define-read-only (get-course (course-id uint))
  (map-get? courses course-id)
)

(define-read-only (get-student-profile (student principal))
  (map-get? student-profiles student)
)

(define-read-only (get-enrollment (course-id uint) (student principal))
  (map-get? course-enrollments { course-id: course-id, student: student })
)

(define-read-only (get-assessment (course-id uint) (assessment-id uint))
  (map-get? assessments { course-id: course-id, assessment-id: assessment-id })
)

(define-read-only (get-assessment-attempt (course-id uint) (assessment-id uint) (student principal))
  (map-get? assessment-attempts { course-id: course-id, assessment-id: assessment-id, student: student })
)

(define-read-only (get-certificate-metadata (certificate-id uint))
  (map-get? certificate-metadata certificate-id)
)

(define-read-only (get-learning-points-balance (student principal))
  (ft-get-balance learning-points student)
)

(define-public (create-course 
  (title (string-ascii 100))
  (description (string-ascii 500))
  (duration-blocks uint)
  (reward-points uint)
  (certificate-reward bool))
  (let ((course-id (var-get next-course-id)))
    (asserts! (> (len title) u0) err-invalid-input)
    (asserts! (> duration-blocks u0) err-invalid-input)
    (map-set courses course-id
      {
        title: title,
        instructor: tx-sender,
        description: description,
        duration-blocks: duration-blocks,
        reward-points: reward-points,
        certificate-reward: certificate-reward,
        is-active: true,
        created-at: stacks-block-height
      }
    )
    (var-set next-course-id (+ course-id u1))
    (ok course-id)
  )
)

(define-public (enroll-in-course (course-id uint))
  (let ((course (unwrap! (map-get? courses course-id) err-not-found))
        (existing-enrollment (map-get? course-enrollments { course-id: course-id, student: tx-sender })))
    (asserts! (get is-active course) err-course-not-active)
    (asserts! (is-none existing-enrollment) err-already-enrolled)
    (map-set course-enrollments 
      { course-id: course-id, student: tx-sender }
      {
        enrolled-at: stacks-block-height,
        completed-at: none,
        progress: u0,
        is-completed: false
      }
    )
    (update-student-profile tx-sender)
    (ok true)
  )
)

(define-public (create-assessment 
  (course-id uint)
  (assessment-id uint)
  (title (string-ascii 100))
  (passing-score uint)
  (max-attempts uint))
  (let ((course (unwrap! (map-get? courses course-id) err-not-found)))
    (asserts! (is-eq (get instructor course) tx-sender) err-unauthorized)
    (asserts! (> (len title) u0) err-invalid-input)
    (asserts! (and (> passing-score u0) (<= passing-score u100)) err-invalid-input)
    (map-set assessments 
      { course-id: course-id, assessment-id: assessment-id }
      {
        title: title,
        passing-score: passing-score,
        max-attempts: max-attempts,
        is-active: true
      }
    )
    (ok true)
  )
)

(define-public (submit-assessment 
  (course-id uint)
  (assessment-id uint)
  (score uint))
  (let ((course (unwrap! (map-get? courses course-id) err-not-found))
        (assessment (unwrap! (map-get? assessments { course-id: course-id, assessment-id: assessment-id }) err-assessment-not-found))
        (enrollment (unwrap! (map-get? course-enrollments { course-id: course-id, student: tx-sender }) err-not-enrolled))
        (existing-attempt (map-get? assessment-attempts { course-id: course-id, assessment-id: assessment-id, student: tx-sender })))
    (asserts! (get is-active assessment) err-assessment-not-found)
    (asserts! (<= score u100) err-invalid-input)
    (let ((current-attempts (match existing-attempt
                              some-attempt (get attempts some-attempt)
                              u0))
          (best-score (match existing-attempt
                        some-attempt (get best-score some-attempt)
                        u0)))
      (asserts! (< current-attempts (get max-attempts assessment)) err-invalid-input)
      (let ((new-best-score (if (> score best-score) score best-score))
            (passed (>= score (get passing-score assessment))))
        (map-set assessment-attempts
          { course-id: course-id, assessment-id: assessment-id, student: tx-sender }
          {
            attempts: (+ current-attempts u1),
            best-score: new-best-score,
            last-attempt: stacks-block-height,
            passed: passed
          }
        )
        (if passed
          (try! (ft-mint? learning-points (get reward-points course) tx-sender))
          true
        )
        (ok passed)
      )
    )
  )
)

(define-public (complete-course (course-id uint) (final-score uint))
  (let ((course (unwrap! (map-get? courses course-id) err-not-found))
        (enrollment (unwrap! (map-get? course-enrollments { course-id: course-id, student: tx-sender }) err-not-enrolled)))
    (asserts! (not (get is-completed enrollment)) err-already-completed)
    (asserts! (<= final-score u100) err-invalid-input)
    (map-set course-enrollments
      { course-id: course-id, student: tx-sender }
      (merge enrollment {
        completed-at: (some stacks-block-height),
        progress: u100,
        is-completed: true
      })
    )
    (try! (ft-mint? learning-points (get reward-points course) tx-sender))
    (if (get certificate-reward course)
      (issue-certificate course-id final-score)
      (ok true)
    )
  )
)

(define-private (issue-certificate (course-id uint) (final-score uint))
  (let ((certificate-id (var-get next-certificate-id)))
    (try! (nft-mint? course-certificate certificate-id tx-sender))
    (map-set certificate-metadata certificate-id
      {
        course-id: course-id,
        student: tx-sender,
        issued-at: stacks-block-height,
        final-score: final-score
      }
    )
    (var-set next-certificate-id (+ certificate-id u1))
    (update-student-certificates tx-sender)
    (ok true)
  )
)

(define-private (update-student-profile (student principal))
  (let ((existing-profile (map-get? student-profiles student)))
    (match existing-profile
      some-profile (map-set student-profiles student
                     (merge some-profile { total-courses: (+ (get total-courses some-profile) u1) }))
      (map-set student-profiles student
        {
          total-courses: u1,
          total-points: u0,
          certificates-earned: u0,
          joined-at: stacks-block-height
        })
    )
  )
)

(define-private (update-student-certificates (student principal))
  (let ((existing-profile (unwrap! (map-get? student-profiles student) false)))
    (map-set student-profiles student
      (merge existing-profile { certificates-earned: (+ (get certificates-earned existing-profile) u1) }))
  )
)

(define-public (transfer-certificate (certificate-id uint) (recipient principal))
  (begin
    (asserts! (is-eq (some tx-sender) (nft-get-owner? course-certificate certificate-id)) err-unauthorized)
    (nft-transfer? course-certificate certificate-id tx-sender recipient)
  )
)

(define-public (deactivate-course (course-id uint))
  (let ((course (unwrap! (map-get? courses course-id) err-not-found)))
    (asserts! (is-eq (get instructor course) tx-sender) err-unauthorized)
    (map-set courses course-id (merge course { is-active: false }))
    (ok true)
  )
)

(define-public (update-course-progress (course-id uint) (student principal) (progress uint))
  (let ((course (unwrap! (map-get? courses course-id) err-not-found))
        (enrollment (unwrap! (map-get? course-enrollments { course-id: course-id, student: student }) err-not-enrolled)))
    (asserts! (is-eq (get instructor course) tx-sender) err-unauthorized)
    (asserts! (<= progress u100) err-invalid-input)
    (map-set course-enrollments
      { course-id: course-id, student: student }
      (merge enrollment { progress: progress })
    )
    (ok true)
  )
)


(define-map learning-streaks
  principal
  {
    current-streak: uint,
    longest-streak: uint,
    last-activity-block: uint,
    streak-multiplier: uint,
    total-streak-rewards: uint
  }
)

(define-read-only (get-learning-streak (student principal))
  (map-get? learning-streaks student)
)

(define-read-only (calculate-streak-multiplier (streak uint))
  (if (<= streak u7)
    u1
    (if (<= streak u14)
      u2
      (if (<= streak u30)
        u3
        (if (<= streak u60)
          u4
          max-streak-multiplier
        )
      )
    )
  )
)

(define-private (update-learning-streak (student principal))
  (let ((existing-streak (map-get? learning-streaks student))
        (current-block stacks-block-height))
    (match existing-streak
      some-streak 
        (let ((last-block (get last-activity-block some-streak))
              (current-streak (get current-streak some-streak))
              (longest-streak (get longest-streak some-streak))
              (blocks-since-last (- current-block last-block)))
          (if (<= blocks-since-last blocks-per-day)
            (let ((new-streak (+ current-streak u1))
                  (new-longest (if (> (+ current-streak u1) longest-streak) (+ current-streak u1) longest-streak))
                  (multiplier (calculate-streak-multiplier new-streak)))
              (map-set learning-streaks student
                {
                  current-streak: new-streak,
                  longest-streak: new-longest,
                  last-activity-block: current-block,
                  streak-multiplier: multiplier,
                  total-streak-rewards: (get total-streak-rewards some-streak)
                }))
            (map-set learning-streaks student
              {
                current-streak: u1,
                longest-streak: longest-streak,
                last-activity-block: current-block,
                streak-multiplier: u1,
                total-streak-rewards: (get total-streak-rewards some-streak)
              })))
      (map-set learning-streaks student
        {
          current-streak: u1,
          longest-streak: u1,
          last-activity-block: current-block,
          streak-multiplier: u1,
          total-streak-rewards: u0
        }))
  )
)

(define-public (claim-streak-bonus)
  (let ((streak-data (unwrap! (map-get? learning-streaks tx-sender) err-streak-not-found))
        (bonus-points (* (get streak-multiplier streak-data) u10)))
    (try! (ft-mint? learning-points bonus-points tx-sender))
    (map-set learning-streaks tx-sender
      (merge streak-data { total-streak-rewards: (+ (get total-streak-rewards streak-data) bonus-points) }))
    (ok bonus-points)
  )
)


(define-map peer-reviews
  { course-id: uint, student: principal, reviewer: principal }
  {
    score: uint,
    feedback: (string-ascii 200),
    submitted-at: uint,
    is-validated: bool
  }
)

(define-map review-summary
  { course-id: uint, student: principal }
  {
    total-reviews: uint,
    average-score: uint,
    consensus-reached: bool,
    final-validation: bool
  }
)

(define-map reviewer-reputation
  principal
  {
    total-reviews: uint,
    accuracy-score: uint,
    reputation-points: uint,
    trusted-reviewer: bool
  }
)

(define-read-only (get-peer-review (course-id uint) (student principal) (reviewer principal))
  (map-get? peer-reviews { course-id: course-id, student: student, reviewer: reviewer })
)

(define-read-only (get-review-summary (course-id uint) (student principal))
  (map-get? review-summary { course-id: course-id, student: student })
)

(define-read-only (get-reviewer-reputation (reviewer principal))
  (map-get? reviewer-reputation reviewer)
)

(define-public (submit-peer-review 
  (course-id uint)
  (student principal)
  (score uint)
  (feedback (string-ascii 200)))
  (let ((course (unwrap! (map-get? courses course-id) err-not-found))
        (reviewer-enrollment (unwrap! (map-get? course-enrollments { course-id: course-id, student: tx-sender }) err-not-enrolled))
        (student-enrollment (unwrap! (map-get? course-enrollments { course-id: course-id, student: student }) err-not-enrolled)))
    (asserts! (not (is-eq tx-sender student)) err-cannot-review-self)
    (asserts! (get is-completed reviewer-enrollment) err-not-enrolled)
    (asserts! (get is-completed student-enrollment) err-not-enrolled)
    (asserts! (<= score u100) err-invalid-input)
    (asserts! (is-none (map-get? peer-reviews { course-id: course-id, student: student, reviewer: tx-sender })) err-already-reviewed)
    (begin
      (map-set peer-reviews 
        { course-id: course-id, student: student, reviewer: tx-sender }
        {
          score: score,
          feedback: feedback,
          submitted-at: stacks-block-height,
          is-validated: false
        })
      (unwrap-panic (update-review-summary course-id student))
      (unwrap-panic (update-reviewer-reputation tx-sender))
      (try! (ft-mint? learning-points reviewer-reward-points tx-sender))
      (ok true)
    )
  )
)

(define-private (update-review-summary (course-id uint) (student principal))
  (let ((existing-summary (map-get? review-summary { course-id: course-id, student: student })))
    (match existing-summary
      some-summary 
        (let ((new-total (+ (get total-reviews some-summary) u1)))
          (map-set review-summary { course-id: course-id, student: student }
            (merge some-summary { 
              total-reviews: new-total,
              consensus-reached: (>= new-total min-reviews-required)
            }))
          (ok true))
      (begin
        (map-set review-summary { course-id: course-id, student: student }
          {
            total-reviews: u1,
            average-score: u0,
            consensus-reached: false,
            final-validation: false
          })
        (ok true))
    )
  )
)

(define-private (update-reviewer-reputation (reviewer principal))
  (let ((existing-rep (map-get? reviewer-reputation reviewer)))
    (match existing-rep
      some-rep 
        (let ((new-total (+ (get total-reviews some-rep) u1)))
          (map-set reviewer-reputation reviewer
            (merge some-rep { 
              total-reviews: new-total,
              reputation-points: (+ (get reputation-points some-rep) u1),
              trusted-reviewer: (>= new-total u10)
            }))
          (ok true))
      (begin
        (map-set reviewer-reputation reviewer
          {
            total-reviews: u1,
            accuracy-score: u100,
            reputation-points: u1,
            trusted-reviewer: false
          })
        (ok true))
    )
  )
)