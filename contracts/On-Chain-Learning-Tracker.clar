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

(define-constant err-goal-not-found (err u120))
(define-constant err-goal-already-completed (err u121))
(define-constant err-milestone-already-claimed (err u122))
(define-constant milestone-reward-base u20)

(define-constant err-domain-not-found (err u130))
(define-constant err-insufficient-skill-points (err u131))
(define-constant err-badge-already-claimed (err u132))
(define-constant bronze-threshold u50)
(define-constant silver-threshold u150)
(define-constant gold-threshold u300)
(define-constant badge-claim-bonus u25)

(define-constant referrer-reward-percentage u20)
(define-constant max-referrals-per-student u100)
(define-constant err-max-referrals-reached (err u140))
(define-constant err-referral-not-found (err u141))
(define-constant err-self-referral (err u142))

(define-data-var next-goal-id uint u1)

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

(define-map learning-goals
  uint
  {
    student: principal,
    title: (string-ascii 100),
    description: (string-ascii 300),
    target-courses: uint,
    target-points: uint,
    milestone-count: uint,
    created-at: uint,
    deadline-blocks: uint,
    is-active: bool,
    is-completed: bool
  }
)

(define-map goal-progress
  uint
  {
    courses-completed: uint,
    points-earned: uint,
    milestones-claimed: uint,
    last-update: uint,
    completion-percentage: uint
  }
)

(define-map student-goals
  principal
  {
    active-goals: uint,
    completed-goals: uint,
    total-milestone-rewards: uint,
    goal-success-rate: uint
  }
)

(define-read-only (get-learning-goal (goal-id uint))
  (map-get? learning-goals goal-id)
)

(define-read-only (get-goal-progress (goal-id uint))
  (map-get? goal-progress goal-id)
)

(define-read-only (get-student-goals (student principal))
  (map-get? student-goals student)
)

(define-public (create-learning-goal
  (title (string-ascii 100))
  (description (string-ascii 300))
  (target-courses uint)
  (target-points uint)
  (milestone-count uint)
  (deadline-blocks uint))
  (let ((goal-id (var-get next-goal-id)))
    (asserts! (> (len title) u0) err-invalid-input)
    (asserts! (> target-courses u0) err-invalid-input)
    (asserts! (> target-points u0) err-invalid-input)
    (asserts! (and (> milestone-count u0) (<= milestone-count u10)) err-invalid-input)
    (asserts! (> deadline-blocks stacks-block-height) err-invalid-input)
    (map-set learning-goals goal-id
      {
        student: tx-sender,
        title: title,
        description: description,
        target-courses: target-courses,
        target-points: target-points,
        milestone-count: milestone-count,
        created-at: stacks-block-height,
        deadline-blocks: deadline-blocks,
        is-active: true,
        is-completed: false
      }
    )
    (map-set goal-progress goal-id
      {
        courses-completed: u0,
        points-earned: u0,
        milestones-claimed: u0,
        last-update: stacks-block-height,
        completion-percentage: u0
      }
    )
    (var-set next-goal-id (+ goal-id u1))
    (update-student-goal-stats tx-sender true)
    (ok goal-id)
  )
)

(define-public (update-goal-progress (goal-id uint))
  (let ((goal (unwrap! (map-get? learning-goals goal-id) err-goal-not-found))
        (current-progress (unwrap! (map-get? goal-progress goal-id) err-goal-not-found))
        (student-profile (unwrap! (map-get? student-profiles (get student goal)) err-not-found)))
    (asserts! (is-eq tx-sender (get student goal)) err-unauthorized)
    (asserts! (get is-active goal) err-goal-not-found)
    (asserts! (not (get is-completed goal)) err-goal-already-completed)
    (let ((current-courses (get total-courses student-profile))
          (current-points (get total-points student-profile))
          (course-percentage (/ (* current-courses u100) (get target-courses goal)))
          (points-percentage (/ (* current-points u100) (get target-points goal)))
          (completion-percentage (/ (+ course-percentage points-percentage) u2)))
      (map-set goal-progress goal-id
        (merge current-progress {
          courses-completed: current-courses,
          points-earned: current-points,
          last-update: stacks-block-height,
          completion-percentage: completion-percentage
        })
      )
      (begin
        (if (and (>= current-courses (get target-courses goal))
                 (>= current-points (get target-points goal)))
          (unwrap-panic (complete-learning-goal goal-id))
          true
        )
        (ok completion-percentage)
      )
    )
  )
)

(define-public (claim-milestone-reward (goal-id uint) (milestone-number uint))
  (let ((goal (unwrap! (map-get? learning-goals goal-id) err-goal-not-found))
        (progress (unwrap! (map-get? goal-progress goal-id) err-goal-not-found)))
    (asserts! (is-eq tx-sender (get student goal)) err-unauthorized)
    (asserts! (get is-active goal) err-goal-not-found)
    (asserts! (<= milestone-number (get milestone-count goal)) err-invalid-input)
    (asserts! (< (get milestones-claimed progress) milestone-number) err-milestone-already-claimed)
    (let ((required-percentage (/ (* milestone-number u100) (get milestone-count goal))))
      (asserts! (>= (get completion-percentage progress) required-percentage) err-invalid-input)
      (let ((reward-amount (* milestone-reward-base milestone-number)))
        (try! (ft-mint? learning-points reward-amount tx-sender))
        (map-set goal-progress goal-id
          (merge progress { milestones-claimed: milestone-number })
        )
        (update-milestone-rewards tx-sender reward-amount)
        (ok reward-amount)
      )
    )
  )
)

(define-private (complete-learning-goal (goal-id uint))
  (let ((goal (unwrap! (map-get? learning-goals goal-id) err-goal-not-found))
        (completion-bonus (* milestone-reward-base u5)))
    (map-set learning-goals goal-id
      (merge goal { is-completed: true, is-active: false })
    )
    (try! (ft-mint? learning-points completion-bonus tx-sender))
    (update-student-goal-stats (get student goal) false)
    (ok true)
  )
)

(define-private (update-student-goal-stats (student principal) (is-new-goal bool))
  (let ((existing-stats (map-get? student-goals student)))
    (match existing-stats
      some-stats (map-set student-goals student
                   (merge some-stats {
                     active-goals: (if is-new-goal 
                                    (+ (get active-goals some-stats) u1)
                                    (- (get active-goals some-stats) u1)),
                     completed-goals: (if is-new-goal
                                       (get completed-goals some-stats)
                                       (+ (get completed-goals some-stats) u1))
                   }))
      (map-set student-goals student
        {
          active-goals: (if is-new-goal u1 u0),
          completed-goals: (if is-new-goal u0 u1),
          total-milestone-rewards: u0,
          goal-success-rate: u100
        })
    )
  )
)

(define-private (update-milestone-rewards (student principal) (reward-amount uint))
  (let ((existing-stats (unwrap! (map-get? student-goals student) false)))
    (map-set student-goals student
      (merge existing-stats { 
        total-milestone-rewards: (+ (get total-milestone-rewards existing-stats) reward-amount) 
      }))
  )
)


(define-map skill-domains
  (string-ascii 50)
  {
    name: (string-ascii 50),
    description: (string-ascii 200),
    total-badges-issued: uint,
    active-learners: uint,
    created-at: uint
  }
)

(define-map student-skill-points
  { domain: (string-ascii 50), student: principal }
  {
    points: uint,
    courses-completed: uint,
    highest-badge-tier: uint,
    last-activity: uint
  }
)

(define-map skill-badges
  { domain: (string-ascii 50), student: principal, tier: uint }
  {
    earned-at: uint,
    points-at-earn: uint,
    badge-number: uint,
    is-active: bool
  }
)

(define-map domain-stats
  (string-ascii 50)
  {
    bronze-badges: uint,
    silver-badges: uint,
    gold-badges: uint,
    total-points-awarded: uint
  }
)

(define-read-only (get-student-skill-points (domain (string-ascii 50)) (student principal))
  (map-get? student-skill-points { domain: domain, student: student })
)

(define-read-only (get-skill-badge (domain (string-ascii 50)) (student principal) (tier uint))
  (map-get? skill-badges { domain: domain, student: student, tier: tier })
)

(define-read-only (get-domain-stats (domain (string-ascii 50)))
  (map-get? domain-stats domain)
)

(define-read-only (get-skill-domain (domain (string-ascii 50)))
  (map-get? skill-domains domain)
)

(define-public (register-skill-domain 
  (domain (string-ascii 50))
  (name (string-ascii 50))
  (description (string-ascii 200)))
  (begin
    (asserts! (> (len domain) u0) err-invalid-input)
    (asserts! (> (len name) u0) err-invalid-input)
    (map-set skill-domains domain
      {
        name: name,
        description: description,
        total-badges-issued: u0,
        active-learners: u0,
        created-at: stacks-block-height
      }
    )
    (map-set domain-stats domain
      {
        bronze-badges: u0,
        silver-badges: u0,
        gold-badges: u0,
        total-points-awarded: u0
      }
    )
    (ok true)
  )
)

(define-public (award-skill-points 
  (domain (string-ascii 50))
  (student principal)
  (points uint))
  (let ((domain-data (unwrap! (map-get? skill-domains domain) err-domain-not-found))
        (existing-points (map-get? student-skill-points { domain: domain, student: student })))
    (asserts! (> points u0) err-invalid-input)
    (match existing-points
      some-points 
        (map-set student-skill-points { domain: domain, student: student }
          {
            points: (+ (get points some-points) points),
            courses-completed: (+ (get courses-completed some-points) u1),
            highest-badge-tier: (get highest-badge-tier some-points),
            last-activity: stacks-block-height
          })
      (map-set student-skill-points { domain: domain, student: student }
        {
          points: points,
          courses-completed: u1,
          highest-badge-tier: u0,
          last-activity: stacks-block-height
        })
    )
    (update-domain-total-points domain points)
    (ok true)
  )
)

(define-public (claim-skill-badge (domain (string-ascii 50)) (tier uint))
  (let ((student-points (unwrap! (map-get? student-skill-points { domain: domain, student: tx-sender }) err-domain-not-found))
        (domain-data (unwrap! (map-get? skill-domains domain) err-domain-not-found))
        (existing-badge (map-get? skill-badges { domain: domain, student: tx-sender, tier: tier })))
    (asserts! (is-none existing-badge) err-badge-already-claimed)
    (asserts! (< (get highest-badge-tier student-points) tier) err-badge-already-claimed)
    (asserts! (>= (get points student-points) (get-tier-threshold tier)) err-insufficient-skill-points)
    (let ((badge-count (+ (get total-badges-issued domain-data) u1)))
      (map-set skill-badges { domain: domain, student: tx-sender, tier: tier }
        {
          earned-at: stacks-block-height,
          points-at-earn: (get points student-points),
          badge-number: badge-count,
          is-active: true
        }
      )
      (map-set student-skill-points { domain: domain, student: tx-sender }
        (merge student-points { highest-badge-tier: tier })
      )
      (map-set skill-domains domain
        (merge domain-data { total-badges-issued: badge-count })
      )
      (update-tier-badge-count domain tier)
      (try! (ft-mint? learning-points badge-claim-bonus tx-sender))
      (ok tier)
    )
  )
)

(define-read-only (get-tier-threshold (tier uint))
  (if (is-eq tier u1)
    bronze-threshold
    (if (is-eq tier u2)
      silver-threshold
      (if (is-eq tier u3)
        gold-threshold
        u0
      )
    )
  )
)

(define-private (update-domain-total-points (domain (string-ascii 50)) (points uint))
  (let ((stats (unwrap! (map-get? domain-stats domain) false)))
    (map-set domain-stats domain
      (merge stats { total-points-awarded: (+ (get total-points-awarded stats) points) }))
  )
)

(define-private (update-tier-badge-count (domain (string-ascii 50)) (tier uint))
  (let ((stats (unwrap! (map-get? domain-stats domain) false)))
    (if (is-eq tier u1)
      (map-set domain-stats domain
        (merge stats { bronze-badges: (+ (get bronze-badges stats) u1) }))
      (if (is-eq tier u2)
        (map-set domain-stats domain
          (merge stats { silver-badges: (+ (get silver-badges stats) u1) }))
        (if (is-eq tier u3)
          (map-set domain-stats domain
            (merge stats { gold-badges: (+ (get gold-badges stats) u1) }))
          false
        )
      )
    )
  )
)


(define-map course-referrals
  { course-id: uint, student: principal }
  {
    referrer: principal,
    enrolled-at: uint,
    reward-paid: bool,
    course-completed: bool
  }
)

(define-map referrer-stats
  principal
  {
    total-referrals: uint,
    successful-completions: uint,
    total-rewards-earned: uint,
    active-referrals: uint,
    conversion-rate: uint
  }
)

(define-read-only (get-course-referral (course-id uint) (student principal))
  (map-get? course-referrals { course-id: course-id, student: student })
)

(define-read-only (get-referrer-stats (referrer principal))
  (map-get? referrer-stats referrer)
)

(define-public (enroll-with-referral (course-id uint) (referrer principal))
  (let ((course (unwrap! (map-get? courses course-id) err-not-found))
        (existing-enrollment (map-get? course-enrollments { course-id: course-id, student: tx-sender }))
        (referrer-data (map-get? referrer-stats referrer)))
    (asserts! (get is-active course) err-course-not-active)
    (asserts! (is-none existing-enrollment) err-already-enrolled)
    (asserts! (not (is-eq tx-sender referrer)) err-self-referral)
    (match referrer-data
      some-data (asserts! (< (get total-referrals some-data) max-referrals-per-student) err-max-referrals-reached)
      true
    )
    (map-set course-enrollments 
      { course-id: course-id, student: tx-sender }
      {
        enrolled-at: stacks-block-height,
        completed-at: none,
        progress: u0,
        is-completed: false
      }
    )
    (map-set course-referrals
      { course-id: course-id, student: tx-sender }
      {
        referrer: referrer,
        enrolled-at: stacks-block-height,
        reward-paid: false,
        course-completed: false
      }
    )
    (update-student-profile tx-sender)
    (update-referrer-enrollment-stats referrer)
    (ok true)
  )
)

(define-public (process-referral-reward (course-id uint) (student principal))
  (let ((referral-data (unwrap! (map-get? course-referrals { course-id: course-id, student: student }) err-referral-not-found))
        (course (unwrap! (map-get? courses course-id) err-not-found))
        (enrollment (unwrap! (map-get? course-enrollments { course-id: course-id, student: student }) err-not-enrolled)))
    (asserts! (get is-completed enrollment) err-not-enrolled)
    (asserts! (not (get reward-paid referral-data)) err-already-completed)
    (let ((referrer (get referrer referral-data))
          (reward-amount (/ (* (get reward-points course) referrer-reward-percentage) u100)))
      (try! (ft-mint? learning-points reward-amount referrer))
      (map-set course-referrals { course-id: course-id, student: student }
        (merge referral-data { reward-paid: true, course-completed: true })
      )
      (update-referrer-completion-stats referrer reward-amount)
      (ok reward-amount)
    )
  )
)

(define-private (update-referrer-enrollment-stats (referrer principal))
  (let ((existing-stats (map-get? referrer-stats referrer)))
    (match existing-stats
      some-stats 
        (map-set referrer-stats referrer
          (merge some-stats {
            total-referrals: (+ (get total-referrals some-stats) u1),
            active-referrals: (+ (get active-referrals some-stats) u1)
          }))
      (map-set referrer-stats referrer
        {
          total-referrals: u1,
          successful-completions: u0,
          total-rewards-earned: u0,
          active-referrals: u1,
          conversion-rate: u0
        })
    )
  )
)

(define-private (update-referrer-completion-stats (referrer principal) (reward uint))
  (let ((stats (unwrap! (map-get? referrer-stats referrer) false))
        (new-completions (+ (get successful-completions stats) u1))
        (new-rewards (+ (get total-rewards-earned stats) reward))
        (new-active (- (get active-referrals stats) u1)))
    (map-set referrer-stats referrer
      (merge stats {
        successful-completions: new-completions,
        total-rewards-earned: new-rewards,
        active-referrals: new-active,
        conversion-rate: (/ (* new-completions u100) (get total-referrals stats))
      }))
  )
)