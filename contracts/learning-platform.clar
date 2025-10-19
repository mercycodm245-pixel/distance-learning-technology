;; Distance Learning Platform Smart Contract
;; Manages course hosting, student engagement, assessment delivery, and analytics

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-course-not-found (err u101))
(define-constant err-student-not-enrolled (err u102))
(define-constant err-unauthorized-access (err u103))
(define-constant err-assessment-not-found (err u104))
(define-constant err-invalid-score (err u105))

;; Data Variables
(define-data-var course-counter uint u0)
(define-data-var assessment-counter uint u0)
(define-data-var engagement-counter uint u0)

;; Data Maps
(define-map courses
    { course-id: uint }
    {
        title: (string-ascii 200),
        instructor: principal,
        description: (string-ascii 500),
        duration-weeks: uint,
        max-students: uint,
        enrolled-count: uint,
        course-status: (string-ascii 20),
        created-date: uint,
        start-date: uint,
        completion-rate: uint
    }
)

(define-map student-enrollments
    { student: principal, course-id: uint }
    {
        enrollment-date: uint,
        progress-percentage: uint,
        last-activity: uint,
        completion-status: (string-ascii 20),
        final-grade: uint
    }
)

(define-map assessments
    { assessment-id: uint }
    {
        course-id: uint,
        title: (string-ascii 150),
        assessment-type: (string-ascii 30),
        total-questions: uint,
        passing-score: uint,
        time-limit: uint,
        available-from: uint,
        available-until: uint,
        attempts-allowed: uint
    }
)

(define-map student-assessments
    { student: principal, assessment-id: uint }
    {
        attempt-count: uint,
        best-score: uint,
        last-attempt: uint,
        time-spent: uint,
        status: (string-ascii 20)
    }
)

(define-map engagement-analytics
    { engagement-id: uint }
    {
        course-id: uint,
        student: principal,
        activity-type: (string-ascii 50),
        session-duration: uint,
        resources-accessed: uint,
        interaction-count: uint,
        timestamp: uint
    }
)

;; Public Functions
(define-public (create-course (title (string-ascii 200)) (description (string-ascii 500)) 
                             (duration-weeks uint) (max-students uint) (start-date uint))
    (let
        (
            (course-id (+ (var-get course-counter) u1))
        )
        (map-set courses
            { course-id: course-id }
            {
                title: title,
                instructor: tx-sender,
                description: description,
                duration-weeks: duration-weeks,
                max-students: max-students,
                enrolled-count: u0,
                course-status: "draft",
                created-date: stacks-block-height,
                start-date: start-date,
                completion-rate: u0
            }
        )
        
        (var-set course-counter course-id)
        (ok course-id)
    )
)

(define-public (publish-course (course-id uint))
    (let
        (
            (course (unwrap! (map-get? courses { course-id: course-id }) err-course-not-found))
        )
        (asserts! (is-eq (get instructor course) tx-sender) err-unauthorized-access)
        
        (map-set courses
            { course-id: course-id }
            (merge course { course-status: "published" })
        )
        
        (ok true)
    )
)

(define-public (enroll-student (course-id uint))
    (let
        (
            (course (unwrap! (map-get? courses { course-id: course-id }) err-course-not-found))
        )
        (asserts! (is-eq (get course-status course) "published") err-unauthorized-access)
        (asserts! (< (get enrolled-count course) (get max-students course)) err-unauthorized-access)
        
        (map-set student-enrollments
            { student: tx-sender, course-id: course-id }
            {
                enrollment-date: stacks-block-height,
                progress-percentage: u0,
                last-activity: stacks-block-height,
                completion-status: "active",
                final-grade: u0
            }
        )
        
        ;; Update enrolled count
        (map-set courses
            { course-id: course-id }
            (merge course { enrolled-count: (+ (get enrolled-count course) u1) })
        )
        
        (ok true)
    )
)

(define-public (update-student-progress (course-id uint) (student principal) (progress-percentage uint))
    (let
        (
            (course (unwrap! (map-get? courses { course-id: course-id }) err-course-not-found))
            (enrollment (unwrap! (map-get? student-enrollments { student: student, course-id: course-id }) err-student-not-enrolled))
        )
        (asserts! (is-eq (get instructor course) tx-sender) err-unauthorized-access)
        
        (map-set student-enrollments
            { student: student, course-id: course-id }
            (merge enrollment { 
                progress-percentage: progress-percentage,
                last-activity: stacks-block-height,
                completion-status: (if (>= progress-percentage u100) "completed" "active")
            })
        )
        
        (ok progress-percentage)
    )
)

(define-public (create-assessment (course-id uint) (title (string-ascii 150)) 
                                 (assessment-type (string-ascii 30)) (total-questions uint) 
                                 (passing-score uint) (time-limit uint) (attempts-allowed uint))
    (let
        (
            (course (unwrap! (map-get? courses { course-id: course-id }) err-course-not-found))
            (assessment-id (+ (var-get assessment-counter) u1))
        )
        (asserts! (is-eq (get instructor course) tx-sender) err-unauthorized-access)
        
        (map-set assessments
            { assessment-id: assessment-id }
            {
                course-id: course-id,
                title: title,
                assessment-type: assessment-type,
                total-questions: total-questions,
                passing-score: passing-score,
                time-limit: time-limit,
                available-from: stacks-block-height,
                available-until: (+ stacks-block-height u1440), ;; Available for ~10 days
                attempts-allowed: attempts-allowed
            }
        )
        
        (var-set assessment-counter assessment-id)
        (ok assessment-id)
    )
)

(define-public (submit-assessment-score (assessment-id uint) (student principal) (score uint) (time-spent uint))
    (let
        (
            (assessment (unwrap! (map-get? assessments { assessment-id: assessment-id }) err-assessment-not-found))
            (student-assessment (default-to 
                { attempt-count: u0, best-score: u0, last-attempt: u0, time-spent: u0, status: "not-started" }
                (map-get? student-assessments { student: student, assessment-id: assessment-id })
            ))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= score u100) err-invalid-score)
        
        (let
            (
                (new-attempt-count (+ (get attempt-count student-assessment) u1))
                (new-best-score (if (> score (get best-score student-assessment)) score (get best-score student-assessment)))
                (pass-status (if (>= score (get passing-score assessment)) "passed" "failed"))
            )
            
            (map-set student-assessments
                { student: student, assessment-id: assessment-id }
                {
                    attempt-count: new-attempt-count,
                    best-score: new-best-score,
                    last-attempt: stacks-block-height,
                    time-spent: time-spent,
                    status: pass-status
                }
            )
            
            (ok new-best-score)
        )
    )
)

(define-public (record-engagement (course-id uint) (activity-type (string-ascii 50)) 
                                 (session-duration uint) (resources-accessed uint) (interaction-count uint))
    (let
        (
            (course (unwrap! (map-get? courses { course-id: course-id }) err-course-not-found))
            (enrollment (unwrap! (map-get? student-enrollments { student: tx-sender, course-id: course-id }) err-student-not-enrolled))
            (engagement-id (+ (var-get engagement-counter) u1))
        )
        (map-set engagement-analytics
            { engagement-id: engagement-id }
            {
                course-id: course-id,
                student: tx-sender,
                activity-type: activity-type,
                session-duration: session-duration,
                resources-accessed: resources-accessed,
                interaction-count: interaction-count,
                timestamp: stacks-block-height
            }
        )
        
        (var-set engagement-counter engagement-id)
        (ok engagement-id)
    )
)

;; Read-only Functions
(define-read-only (get-course (course-id uint))
    (map-get? courses { course-id: course-id })
)

(define-read-only (get-student-enrollment (student principal) (course-id uint))
    (map-get? student-enrollments { student: student, course-id: course-id })
)

(define-read-only (get-assessment (assessment-id uint))
    (map-get? assessments { assessment-id: assessment-id })
)

(define-read-only (get-student-assessment (student principal) (assessment-id uint))
    (map-get? student-assessments { student: student, assessment-id: assessment-id })
)

(define-read-only (get-course-counter)
    (var-get course-counter)
)
