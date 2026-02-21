;; title: pet_adoption_center_management
;; version: 1.0.0
;; summary: Smart contract for Pet Adoption Center Management

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-INVALID-INPUT (err u102))
(define-constant ERR-ALREADY-ADOPTED (err u103))
(define-constant ERR-INSUFFICIENT-FUNDS (err u104))
(define-constant ERR-ADOPTION-FEE-NOT-PAID (err u105))

(define-data-var next-pet-id uint u0)
(define-data-var adoption-fee uint u50000000)
(define-data-var total-adoptions uint u0)
(define-data-var center-balance uint u0)

(define-map pets
  { pet-id: uint }
  {
    name: (string-ascii 50),
    species: (string-ascii 30),
    breed: (string-ascii 50),
    age-months: uint,
    adoption-status: (string-ascii 20),
    owner: principal,
    registration-height: uint,
    adoption-height: uint,
    medical-checkup-completed: bool,
    adoption-fee-paid: bool
  }
)

(define-map adoption-records
  { adoption-id: uint }
  {
    pet-id: uint,
    adopter: principal,
    adoption-date: uint,
    adoption-fee: uint,
    contract-signed: bool
  }
)

(define-map staff-members
  { staff-address: principal }
  {
    role: (string-ascii 30),
    active: bool,
    joined-height: uint
  }
)

(define-map waiting-list
  { applicant: principal }
  {
    pet-id: uint,
    application-height: uint,
    application-approved: bool
  }
)

(define-read-only (get-pet (pet-id uint))
  (map-get? pets { pet-id: pet-id })
)

(define-read-only (get-pet-adoption-status (pet-id uint))
  (let ((pet (map-get? pets { pet-id: pet-id })))
    (if (is-some pet)
      (ok (get adoption-status (unwrap-panic pet)))
      ERR-NOT-FOUND
    )
  )
)

(define-read-only (get-adoption-record (adoption-id uint))
  (map-get? adoption-records { adoption-id: adoption-id })
)

(define-read-only (get-adoption-fee)
  (ok (var-get adoption-fee))
)

(define-read-only (get-total-adoptions)
  (ok (var-get total-adoptions))
)

(define-read-only (get-center-balance)
  (ok (var-get center-balance))
)

(define-read-only (is-staff-member (address principal))
  (let ((staff (map-get? staff-members { staff-address: address })))
    (if (is-some staff)
      (ok (get active (unwrap-panic staff)))
      (ok false)
    )
  )
)

(define-public (register-pet (name (string-ascii 50)) (species (string-ascii 30)) (breed (string-ascii 50)) (age-months uint))
  (let (
    (pet-id (var-get next-pet-id))
    (is-staff (unwrap-panic (is-staff-member tx-sender)))
  )
    (if (not is-staff)
      ERR-UNAUTHORIZED
      (begin
        (map-set pets
          { pet-id: pet-id }
          {
            name: name,
            species: species,
            breed: breed,
            age-months: age-months,
            adoption-status: "available",
            owner: tx-sender,
            registration-height: burn-block-height,
            adoption-height: u0,
            medical-checkup-completed: false,
            adoption-fee-paid: false
          }
        )
        (var-set next-pet-id (+ pet-id u1))
        (ok pet-id)
      )
    )
  )
)

(define-public (complete-medical-checkup (pet-id uint))
  (let (
    (pet (map-get? pets { pet-id: pet-id }))
    (is-staff (unwrap-panic (is-staff-member tx-sender)))
  )
    (if (not is-staff)
      ERR-UNAUTHORIZED
      (if (is-none pet)
        ERR-NOT-FOUND
        (begin
          (map-set pets
            { pet-id: pet-id }
            (merge (unwrap-panic pet) { medical-checkup-completed: true })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (apply-for-adoption (pet-id uint))
  (let ((pet (map-get? pets { pet-id: pet-id })))
    (if (is-none pet)
      ERR-NOT-FOUND
      (begin
        (map-set waiting-list
          { applicant: tx-sender }
          {
            pet-id: pet-id,
            application-height: burn-block-height,
            application-approved: false
          }
        )
        (ok true)
      )
    )
  )
)

(define-public (approve-adoption-application (applicant principal) (pet-id uint))
  (let (
    (is-staff (unwrap-panic (is-staff-member tx-sender)))
    (application (map-get? waiting-list { applicant: applicant }))
  )
    (if (not is-staff)
      ERR-UNAUTHORIZED
      (if (is-none application)
        ERR-NOT-FOUND
        (begin
          (map-set waiting-list
            { applicant: applicant }
            (merge (unwrap-panic application) { application-approved: true })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (complete-adoption (pet-id uint))
  (let (
    (pet (map-get? pets { pet-id: pet-id }))
    (application (map-get? waiting-list { applicant: tx-sender }))
    (adoption-id (var-get total-adoptions))
    (fee (var-get adoption-fee))
  )
    (if (is-none pet)
      ERR-NOT-FOUND
      (if (is-none application)
        ERR-NOT-FOUND
        (if (not (get application-approved (unwrap-panic application)))
          ERR-UNAUTHORIZED
          (if (not (get medical-checkup-completed (unwrap-panic pet)))
            ERR-INVALID-INPUT
            (begin
              (try! (stx-transfer? fee tx-sender CONTRACT-OWNER))
              (map-set pets
                { pet-id: pet-id }
                (merge (unwrap-panic pet) {
                  adoption-status: "adopted",
                  owner: tx-sender,
                  adoption-height: burn-block-height,
                  adoption-fee-paid: true
                })
              )
              (map-set adoption-records
                { adoption-id: adoption-id }
                {
                  pet-id: pet-id,
                  adopter: tx-sender,
                  adoption-date: burn-block-height,
                  adoption-fee: fee,
                  contract-signed: true
                }
              )
              (var-set total-adoptions (+ adoption-id u1))
              (var-set center-balance (+ (var-get center-balance) fee))
              (map-delete waiting-list { applicant: tx-sender })
              (ok adoption-id)
            )
          )
        )
      )
    )
  )
)

(define-public (add-staff-member (staff-address principal) (role (string-ascii 30)))
  (if (not (is-eq tx-sender CONTRACT-OWNER))
    ERR-UNAUTHORIZED
    (begin
      (map-set staff-members
        { staff-address: staff-address }
        {
          role: role,
          active: true,
          joined-height: burn-block-height
        }
      )
      (ok true)
    )
  )
)

(define-public (deactivate-staff-member (staff-address principal))
  (let ((staff (map-get? staff-members { staff-address: staff-address })))
    (if (not (is-eq tx-sender CONTRACT-OWNER))
      ERR-UNAUTHORIZED
      (if (is-none staff)
        ERR-NOT-FOUND
        (begin
          (map-set staff-members
            { staff-address: staff-address }
            (merge (unwrap-panic staff) { active: false })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (update-adoption-fee (new-fee uint))
  (if (not (is-eq tx-sender CONTRACT-OWNER))
    ERR-UNAUTHORIZED
    (begin
      (var-set adoption-fee new-fee)
      (ok true)
    )
  )
)
