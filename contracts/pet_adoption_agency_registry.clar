;; title: pet_adoption_agency_registry
;; version: 1.0.0
;; summary: Smart contract for Pet Adoption Agency Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-AGENCY-EXISTS u409)
(define-constant ERR-PET-NOT-AVAILABLE u410)

(define-data-var agency-counter uint u0)
(define-data-var pet-counter uint u0)

(define-map agencies
  { agency-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    location: (string-ascii 150),
    established-at: uint,
    total-adoptions: uint
  }
)

(define-map agency-by-owner
  { owner: principal }
  { agency-id: uint }
)

(define-map pets
  { pet-id: uint }
  {
    agency-id: uint,
    name: (string-ascii 50),
    species: (string-ascii 30),
    age-months: uint,
    available: bool,
    created-at: uint
  }
)

(define-map adoption-records
  { adoption-id: uint }
  {
    pet-id: uint,
    adopter: principal,
    adoption-date: uint,
    agency-id: uint
  }
)

(define-read-only (get-agency (agency-id uint))
  (map-get? agencies { agency-id: agency-id })
)

(define-read-only (get-pet (pet-id uint))
  (map-get? pets { pet-id: pet-id })
)

(define-read-only (get-agency-by-owner (owner principal))
  (map-get? agency-by-owner { owner: owner })
)

(define-public (register-agency (name (string-ascii 100)) (location (string-ascii 150)))
  (let
    (
      (existing-agency (map-get? agency-by-owner { owner: tx-sender }))
      (new-agency-id (+ (var-get agency-counter) u1))
    )
    (if (is-some existing-agency)
      (err ERR-AGENCY-EXISTS)
      (begin
        (map-set agencies
          { agency-id: new-agency-id }
          {
            owner: tx-sender,
            name: name,
            location: location,
            established-at: burn-block-height,
            total-adoptions: u0
          }
        )
        (map-set agency-by-owner
          { owner: tx-sender }
          { agency-id: new-agency-id }
        )
        (var-set agency-counter new-agency-id)
        (ok new-agency-id)
      )
    )
  )
)

(define-public (add-pet (agency-id uint) (name (string-ascii 50)) (species (string-ascii 30)) (age-months uint))
  (let
    (
      (agency (map-get? agencies { agency-id: agency-id }))
      (new-pet-id (+ (var-get pet-counter) u1))
    )
    (if (is-none agency)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get owner (unwrap! agency (err ERR-NOT-FOUND))) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set pets
            { pet-id: new-pet-id }
            {
              agency-id: agency-id,
              name: name,
              species: species,
              age-months: age-months,
              available: true,
              created-at: burn-block-height
            }
          )
          (var-set pet-counter new-pet-id)
          (ok new-pet-id)
        )
      )
    )
  )
)

(define-public (adopt-pet (pet-id uint))
  (let
    (
      (pet (map-get? pets { pet-id: pet-id }))
      (agency-id (get agency-id (unwrap! pet (err ERR-NOT-FOUND))))
      (agency (map-get? agencies { agency-id: agency-id }))
    )
    (if (is-none pet)
      (err ERR-NOT-FOUND)
      (if (not (get available (unwrap! pet (err ERR-NOT-FOUND))))
        (err ERR-PET-NOT-AVAILABLE)
        (begin
          (map-set pets
            { pet-id: pet-id }
            (merge (unwrap! pet (err ERR-NOT-FOUND)) { available: false })
          )
          (map-set agencies
            { agency-id: agency-id }
            (merge
              (unwrap! agency (err ERR-NOT-FOUND))
              { total-adoptions: (+ (get total-adoptions (unwrap! agency (err ERR-NOT-FOUND))) u1) }
            )
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (update-pet-availability (pet-id uint) (available bool))
  (let
    (
      (pet (map-get? pets { pet-id: pet-id }))
      (agency-id (get agency-id (unwrap! pet (err ERR-NOT-FOUND))))
      (agency (map-get? agencies { agency-id: agency-id }))
    )
    (if (is-none agency)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get owner (unwrap! agency (err ERR-NOT-FOUND))) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set pets
            { pet-id: pet-id }
            (merge (unwrap! pet (err ERR-NOT-FOUND)) { available: available })
          )
          (ok true)
        )
      )
    )
  )
)
