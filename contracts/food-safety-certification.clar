;; Food Safety Certification Platform
;; A comprehensive platform for managing food safety training courses,
;; testing, certificate issuance, and renewal tracking for food service workers.

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-course (err u103))
(define-constant err-test-not-passed (err u104))
(define-constant err-certificate-expired (err u105))
(define-constant err-unauthorized (err u106))

;; Certificate validity period (in blocks - approximately 2 years)
(define-constant certificate-validity-blocks u105120)

;; Data Variables
(define-data-var next-course-id uint u1)
(define-data-var next-certificate-id uint u1)
(define-data-var next-test-id uint u1)

;; Data Maps

;; Courses: course-id -> course details
(define-map courses
  { course-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 500),
    duration-hours: uint,
    passing-score: uint,
    created-by: principal,
    created-at: uint,
    active: bool
  }
)

;; Course enrollments: (course-id, student) -> enrollment details
(define-map enrollments
  { course-id: uint, student: principal }
  {
    enrolled-at: uint,
    completed-at: (optional uint),
    progress-percent: uint
  }
)

;; Test results: test-id -> test details
(define-map test-results
  { test-id: uint }
  {
    course-id: uint,
    student: principal,
    score: uint,
    max-score: uint,
    taken-at: uint,
    passed: bool
  }
)

;; Certificates: certificate-id -> certificate details
(define-map certificates
  { certificate-id: uint }
  {
    student: principal,
    course-id: uint,
    test-id: uint,
    issued-at: uint,
    expires-at: uint,
    valid: bool
  }
)

;; Student certificates lookup: student -> list of certificate-ids
(define-map student-certificates
  { student: principal }
  { certificate-ids: (list 50 uint) }
)

;; Instructors authorization
(define-map authorized-instructors
  { instructor: principal }
  { authorized: bool, authorized-at: uint }
)

;; Read-only functions

(define-read-only (get-course (course-id uint))
  (map-get? courses { course-id: course-id })
)

(define-read-only (get-enrollment (course-id uint) (student principal))
  (map-get? enrollments { course-id: course-id, student: student })
)

(define-read-only (get-certificate (certificate-id uint))
  (map-get? certificates { certificate-id: certificate-id })
)

(define-read-only (get-test-result (test-id uint))
  (map-get? test-results { test-id: test-id })
)

(define-read-only (get-student-certificates (student principal))
  (default-to { certificate-ids: (list) } 
    (map-get? student-certificates { student: student }))
)

(define-read-only (is-certificate-valid (certificate-id uint))
  (match (get-certificate certificate-id)
    cert-data (and 
                (get valid cert-data)
                (> (get expires-at cert-data) stacks-block-height))
    false
  )
)

(define-read-only (is-authorized-instructor (instructor principal))
  (default-to false 
    (get authorized (map-get? authorized-instructors { instructor: instructor })))
)

;; Private functions

(define-private (add-certificate-to-student (student principal) (certificate-id uint))
  (let (
    (current-certs (get certificate-ids (get-student-certificates student)))
    (new-certs (unwrap! (as-max-len? (append current-certs certificate-id) u50) (err u107)))
  )
    (map-set student-certificates 
      { student: student }
      { certificate-ids: new-certs }
    )
    (ok true)
  )
)

;; Public functions

;; Owner functions
(define-public (authorize-instructor (instructor principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set authorized-instructors
      { instructor: instructor }
      { authorized: true, authorized-at: stacks-block-height }
    )
    (ok true)
  )
)

(define-public (revoke-instructor (instructor principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set authorized-instructors
      { instructor: instructor }
      { authorized: false, authorized-at: stacks-block-height }
    )
    (ok true)
  )
)

;; Course management (instructors only)
(define-public (create-course (title (string-ascii 100)) 
                              (description (string-ascii 500)) 
                              (duration-hours uint) 
                              (passing-score uint))
  (let (
    (course-id (var-get next-course-id))
  )
    (asserts! (is-authorized-instructor tx-sender) err-unauthorized)
    (asserts! (and (> duration-hours u0) (<= passing-score u100)) err-invalid-course)
    
    (map-set courses
      { course-id: course-id }
      {
        title: title,
        description: description,
        duration-hours: duration-hours,
        passing-score: passing-score,
        created-by: tx-sender,
        created-at: stacks-block-height,
        active: true
      }
    )
    (var-set next-course-id (+ course-id u1))
    (ok course-id)
  )
)

(define-public (deactivate-course (course-id uint))
  (let (
    (course (unwrap! (get-course course-id) err-not-found))
  )
    (asserts! (or (is-eq tx-sender contract-owner) 
                  (is-eq tx-sender (get created-by course))) err-unauthorized)
    
    (map-set courses
      { course-id: course-id }
      (merge course { active: false })
    )
    (ok true)
  )
)

;; Student enrollment
(define-public (enroll-in-course (course-id uint))
  (let (
    (course (unwrap! (get-course course-id) err-not-found))
  )
    (asserts! (get active course) err-invalid-course)
    (asserts! (is-none (get-enrollment course-id tx-sender)) err-already-exists)
    
    (map-set enrollments
      { course-id: course-id, student: tx-sender }
      {
        enrolled-at: stacks-block-height,
        completed-at: none,
        progress-percent: u0
      }
    )
    (ok true)
  )
)

(define-public (update-course-progress (course-id uint) (progress-percent uint))
  (let (
    (enrollment (unwrap! (get-enrollment course-id tx-sender) err-not-found))
  )
    (asserts! (<= progress-percent u100) err-invalid-course)
    
    (map-set enrollments
      { course-id: course-id, student: tx-sender }
      (merge enrollment { 
        progress-percent: progress-percent,
        completed-at: (if (is-eq progress-percent u100) 
                        (some stacks-block-height) 
                        (get completed-at enrollment))
      })
    )
    (ok true)
  )
)

;; Testing system
(define-public (submit-test-result (course-id uint) (score uint) (max-score uint))
  (let (
    (test-id (var-get next-test-id))
    (course (unwrap! (get-course course-id) err-not-found))
    (enrollment (unwrap! (get-enrollment course-id tx-sender) err-not-found))
    (percentage (/ (* score u100) max-score))
    (passed (>= percentage (get passing-score course)))
  )
    (asserts! (is-some (get completed-at enrollment)) err-invalid-course)
    (asserts! (> max-score u0) err-invalid-course)
    
    (map-set test-results
      { test-id: test-id }
      {
        course-id: course-id,
        student: tx-sender,
        score: score,
        max-score: max-score,
        taken-at: stacks-block-height,
        passed: passed
      }
    )
    (var-set next-test-id (+ test-id u1))
    
    ;; If test passed, issue certificate
    (if passed
      (match (issue-certificate course-id test-id)
        success (ok { test-id: test-id, passed: true, certificate-issued: true })
        error (ok { test-id: test-id, passed: true, certificate-issued: false })
      )
      (ok { test-id: test-id, passed: false, certificate-issued: false })
    )
  )
)

;; Certificate issuance (private helper)
(define-private (issue-certificate (course-id uint) (test-id uint))
  (let (
    (certificate-id (var-get next-certificate-id))
    (expires-at (+ stacks-block-height certificate-validity-blocks))
  )
    (map-set certificates
      { certificate-id: certificate-id }
      {
        student: tx-sender,
        course-id: course-id,
        test-id: test-id,
        issued-at: stacks-block-height,
        expires-at: expires-at,
        valid: true
      }
    )
    (var-set next-certificate-id (+ certificate-id u1))
    (add-certificate-to-student tx-sender certificate-id)
  )
)

;; Certificate renewal
(define-public (renew-certificate (certificate-id uint) (new-test-id uint))
  (let (
    (certificate (unwrap! (get-certificate certificate-id) err-not-found))
    (test (unwrap! (get-test-result new-test-id) err-not-found))
  )
    (asserts! (is-eq tx-sender (get student certificate)) err-unauthorized)
    (asserts! (is-eq tx-sender (get student test)) err-unauthorized)
    (asserts! (get passed test) err-test-not-passed)
    (asserts! (is-eq (get course-id certificate) (get course-id test)) err-invalid-course)
    
    (map-set certificates
      { certificate-id: certificate-id }
      (merge certificate {
        test-id: new-test-id,
        issued-at: stacks-block-height,
        expires-at: (+ stacks-block-height certificate-validity-blocks),
        valid: true
      })
    )
    (ok true)
  )
)

;; Certificate revocation (owner/instructor only)
(define-public (revoke-certificate (certificate-id uint))
  (let (
    (certificate (unwrap! (get-certificate certificate-id) err-not-found))
  )
    (asserts! (or (is-eq tx-sender contract-owner) 
                  (is-authorized-instructor tx-sender)) err-unauthorized)
    
    (map-set certificates
      { certificate-id: certificate-id }
      (merge certificate { valid: false })
    )
    (ok true)
  )
)
