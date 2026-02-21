;; title: early_childhood_education_registry
;; version: 1.0.0
;; summary: Smart contract for Early Childhood Education Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-DATA u400)

(define-data-var contract-owner principal tx-sender)
(define-data-var total-facilities uint u0)

(define-map facilities
  { facility-id: uint }
  {
    name: (string-ascii 100),
    address: (string-ascii 150),
    owner: principal,
    capacity: uint,
    created-at: uint,
    active: bool
  }
)

(define-map enrollments
  { enrollment-id: uint }
  {
    facility-id: uint,
    child-name: (string-ascii 100),
    parent: principal,
    enrollment-date: uint,
    status: (string-ascii 20)
  }
)

(define-map staff
  { staff-id: uint }
  {
    facility-id: uint,
    name: (string-ascii 100),
    role: (string-ascii 50),
    certified: bool,
    hired-at: uint
  }
)

(define-read-only (get-facility (facility-id uint))
  (map-get? facilities { facility-id: facility-id })
)

(define-read-only (get-enrollment (enrollment-id uint))
  (map-get? enrollments { enrollment-id: enrollment-id })
)

(define-read-only (get-total-facilities)
  (ok (var-get total-facilities))
)

(define-public (register-facility (name (string-ascii 100)) (address (string-ascii 150)) (capacity uint))
  (let
    (
      (facility-id (+ (var-get total-facilities) u1))
    )
    (if (> capacity u0)
      (begin
        (map-set facilities
          { facility-id: facility-id }
          {
            name: name,
            address: address,
            owner: tx-sender,
            capacity: capacity,
            created-at: burn-block-height,
            active: true
          }
        )
        (var-set total-facilities facility-id)
        (ok facility-id)
      )
      (err ERR-INVALID-DATA)
    )
  )
)

(define-public (enroll-child (facility-id uint) (child-name (string-ascii 100)) (enrollment-id uint))
  (let
    (
      (facility (map-get? facilities { facility-id: facility-id }))
    )
    (match facility
      facility-data
        (begin
          (map-set enrollments
            { enrollment-id: enrollment-id }
            {
              facility-id: facility-id,
              child-name: child-name,
              parent: tx-sender,
              enrollment-date: burn-block-height,
              status: "active"
            }
          )
          (ok enrollment-id)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (register-staff (facility-id uint) (name (string-ascii 100)) (role (string-ascii 50)) (certified bool) (staff-id uint))
  (let
    (
      (facility (map-get? facilities { facility-id: facility-id }))
    )
    (match facility
      facility-data
        (if (is-eq (get owner facility-data) tx-sender)
          (begin
            (map-set staff
              { staff-id: staff-id }
              {
                facility-id: facility-id,
                name: name,
                role: role,
                certified: certified,
                hired-at: burn-block-height
              }
            )
            (ok staff-id)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-facility (facility-id uint))
  (let
    (
      (facility (map-get? facilities { facility-id: facility-id }))
    )
    (match facility
      facility-data
        (if (is-eq (get owner facility-data) tx-sender)
          (begin
            (map-set facilities
              { facility-id: facility-id }
              (merge facility-data { active: false })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-enrollment-status (enrollment-id uint) (new-status (string-ascii 20)))
  (let
    (
      (enrollment (map-get? enrollments { enrollment-id: enrollment-id }))
    )
    (match enrollment
      enrollment-data
        (if (is-eq (get parent enrollment-data) tx-sender)
          (begin
            (map-set enrollments
              { enrollment-id: enrollment-id }
              (merge enrollment-data { status: new-status })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)
