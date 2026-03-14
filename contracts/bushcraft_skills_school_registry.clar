;; title: bushcraft_skills_school_registry
;; version: 1.0.0
;; summary: Smart contract for Bushcraft Skills School Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant CONTRACT-OWNER tx-sender)

(define-map schools
  { school-id: uint }
  {
    name: (string-ascii 100),
    location: (string-ascii 100),
    owner: principal,
    rating: uint,
    created-at: uint,
    total-students: uint
  }
)

(define-map instructors
  { instructor-id: uint }
  {
    name: (string-ascii 50),
    school-id: uint,
    specialization: (string-ascii 100),
    certified: bool,
    owner: principal,
    created-at: uint
  }
)

(define-map courses
  { course-id: uint }
  {
    title: (string-ascii 100),
    school-id: uint,
    instructor-id: uint,
    level: (string-ascii 20),
    max-students: uint,
    enrolled-count: uint,
    created-at: uint
  }
)

(define-data-var school-counter uint u0)
(define-data-var instructor-counter uint u0)
(define-data-var course-counter uint u0)

(define-public (register-school (name (string-ascii 100)) (location (string-ascii 100)))
  (let ((school-id (+ (var-get school-counter) u1)))
    (map-set schools
      { school-id: school-id }
      {
        name: name,
        location: location,
        owner: tx-sender,
        rating: u0,
        created-at: burn-block-height,
        total-students: u0
      }
    )
    (var-set school-counter school-id)
    (ok school-id)
  )
)

(define-public (register-instructor (name (string-ascii 50)) (school-id uint) (specialization (string-ascii 100)) (certified bool))
  (let ((instructor-id (+ (var-get instructor-counter) u1)))
    (match (map-get? schools { school-id: school-id })
      school
      (begin
        (map-set instructors
          { instructor-id: instructor-id }
          {
            name: name,
            school-id: school-id,
            specialization: specialization,
            certified: certified,
            owner: tx-sender,
            created-at: burn-block-height
          }
        )
        (var-set instructor-counter instructor-id)
        (ok instructor-id)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (create-course (title (string-ascii 100)) (school-id uint) (instructor-id uint) (level (string-ascii 20)) (max-students uint))
  (let ((course-id (+ (var-get course-counter) u1)))
    (match (map-get? instructors { instructor-id: instructor-id })
      instructor
      (if (is-eq (get school-id instructor) school-id)
        (begin
          (map-set courses
            { course-id: course-id }
            {
              title: title,
              school-id: school-id,
              instructor-id: instructor-id,
              level: level,
              max-students: max-students,
              enrolled-count: u0,
              created-at: burn-block-height
            }
          )
          (var-set course-counter course-id)
          (ok course-id)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (rate-school (school-id uint) (rating uint))
  (if (and (>= rating u1) (<= rating u5))
    (match (map-get? schools { school-id: school-id })
      school
      (begin
        (map-set schools
          { school-id: school-id }
          (merge school { rating: rating })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
    (err ERR-INVALID-INPUT)
  )
)

(define-public (enroll-student (course-id uint))
  (match (map-get? courses { course-id: course-id })
    course
    (if (< (get enrolled-count course) (get max-students course))
      (begin
        (map-set courses
          { course-id: course-id }
          (merge course { enrolled-count: (+ (get enrolled-count course) u1) })
        )
        (ok true)
      )
      (err ERR-INVALID-INPUT)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-read-only (get-school (school-id uint))
  (map-get? schools { school-id: school-id })
)

(define-read-only (get-course (course-id uint))
  (map-get? courses { course-id: course-id })
)

(define-read-only (get-instructor (instructor-id uint))
  (map-get? instructors { instructor-id: instructor-id })
)
