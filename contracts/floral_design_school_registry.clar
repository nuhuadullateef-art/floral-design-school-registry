;; title: floral_design_school_registry
;; version: 1.0.0
;; summary: Smart contract for Floral Design School Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-data-var contract-owner principal tx-sender)
(define-data-var total-schools uint u0)
(define-data-var total-students uint u0)

(define-map schools
  { school-id: uint }
  {
    name: (string-ascii 100),
    owner: principal,
    established: uint,
    accredited: bool,
    total-instructors: uint
  }
)

(define-map students
  { student-id: uint }
  {
    name: (string-ascii 100),
    school-id: uint,
    enrollment-date: uint,
    active: bool,
    certifications: uint
  }
)

(define-map instructors
  { instructor-id: uint }
  {
    name: (string-ascii 100),
    school-id: uint,
    specialty: (string-ascii 50),
    certified: bool,
    years-experience: uint
  }
)

(define-map school-ratings
  { school-id: uint }
  {
    total-reviews: uint,
    average-rating: uint,
    last-updated: uint
  }
)

(define-public (register-school (name (string-ascii 100)) (accredited bool))
  (let ((school-id (+ (var-get total-schools) u1)))
    (if (> (len name) u0)
      (begin
        (map-set schools
          { school-id: school-id }
          {
            name: name,
            owner: tx-sender,
            established: burn-block-height,
            accredited: accredited,
            total-instructors: u0
          }
        )
        (var-set total-schools school-id)
        (ok school-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (enroll-student (student-name (string-ascii 100)) (school-id uint))
  (let ((student-id (+ (var-get total-students) u1)))
    (if (is-none (map-get? schools { school-id: school-id }))
      (err ERR-NOT-FOUND)
      (begin
        (map-set students
          { student-id: student-id }
          {
            name: student-name,
            school-id: school-id,
            enrollment-date: burn-block-height,
            active: true,
            certifications: u0
          }
        )
        (var-set total-students student-id)
        (ok student-id)
      )
    )
  )
)

(define-public (add-instructor (school-id uint) (instructor-name (string-ascii 100)) (specialty (string-ascii 50)) (years-exp uint))
  (let ((school-data (map-get? schools { school-id: school-id })))
    (if (is-none school-data)
      (err ERR-NOT-FOUND)
      (if (not (is-eq tx-sender (get owner (unwrap! school-data (err ERR-UNAUTHORIZED)))))
        (err ERR-UNAUTHORIZED)
        (let ((new-instructor-id (+ school-id u1000)))
          (map-set instructors
            { instructor-id: new-instructor-id }
            {
              name: instructor-name,
              school-id: school-id,
              specialty: specialty,
              certified: true,
              years-experience: years-exp
            }
          )
          (ok new-instructor-id)
        )
      )
    )
  )
)

(define-public (award-student-certification (student-id uint))
  (let ((student-data (map-get? students { student-id: student-id })))
    (if (is-none student-data)
      (err ERR-NOT-FOUND)
      (let ((updated-student (unwrap! student-data (err ERR-NOT-FOUND))))
        (map-set students
          { student-id: student-id }
          (merge updated-student { certifications: (+ (get certifications updated-student) u1) })
        )
        (ok true)
      )
    )
  )
)

(define-public (update-school-rating (school-id uint) (rating uint))
  (if (or (< rating u1) (> rating u5))
    (err ERR-INVALID-INPUT)
    (if (is-none (map-get? schools { school-id: school-id }))
      (err ERR-NOT-FOUND)
      (begin
        (map-set school-ratings
          { school-id: school-id }
          {
            total-reviews: (+ (default-to u0 (get total-reviews (map-get? school-ratings { school-id: school-id }))) u1),
            average-rating: rating,
            last-updated: burn-block-height
          }
        )
        (ok true)
      )
    )
  )
)

(define-read-only (get-school-info (school-id uint))
  (map-get? schools { school-id: school-id })
)

(define-read-only (get-student-info (student-id uint))
  (map-get? students { student-id: student-id })
)

(define-read-only (get-school-rating (school-id uint))
  (map-get? school-ratings { school-id: school-id })
)
