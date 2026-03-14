;; title: charter_fishing_boat_registry
;; version: 1.0.0
;; summary: Smart contract for Charter Fishing Boat Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-REGISTERED u409)
(define-constant ERR-INVALID-CAPACITY u400)

(define-data-var total-boats uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map boats
  { boat-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    registration-number: (string-ascii 20),
    capacity: uint,
    license-expiry: uint,
    is-active: bool,
    created-at: uint
  }
)

(define-map boat-registrations
  { registration-number: (string-ascii 20) }
  { boat-id: uint }
)

(define-map owner-boats
  { owner: principal, boat-index: uint }
  { boat-id: uint }
)

(define-read-only (get-boat-details (boat-id uint))
  (map-get? boats { boat-id: boat-id })
)

(define-read-only (get-boat-by-registration (reg-number (string-ascii 20)))
  (match (map-get? boat-registrations { registration-number: reg-number })
    boat-record (map-get? boats { boat-id: (get boat-id boat-record) })
    none
  )
)

(define-read-only (get-total-boats)
  (ok (var-get total-boats))
)

(define-public (register-boat
  (name (string-ascii 100))
  (registration-number (string-ascii 20))
  (capacity uint)
  (license-expiry uint)
)
  (let
    (
      (boat-id (var-get total-boats))
      (owner tx-sender)
    )
    (asserts! (> capacity u0) (err ERR-INVALID-CAPACITY))
    (asserts! (is-none (map-get? boat-registrations { registration-number: registration-number })) (err ERR-ALREADY-REGISTERED))
    (map-set boats
      { boat-id: boat-id }
      {
        owner: owner,
        name: name,
        registration-number: registration-number,
        capacity: capacity,
        license-expiry: license-expiry,
        is-active: true,
        created-at: burn-block-height
      }
    )
    (map-set boat-registrations
      { registration-number: registration-number }
      { boat-id: boat-id }
    )
    (map-set owner-boats
      { owner: owner, boat-index: boat-id }
      { boat-id: boat-id }
    )
    (var-set total-boats (+ boat-id u1))
    (ok boat-id)
  )
)

(define-public (update-boat-status (boat-id uint) (is-active bool))
  (let ((boat (map-get? boats { boat-id: boat-id })))
    (match boat
      boat-record
      (begin
        (asserts! (is-eq (get owner boat-record) tx-sender) (err ERR-UNAUTHORIZED))
        (map-set boats
          { boat-id: boat-id }
          (merge boat-record { is-active: is-active })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (renew-license (boat-id uint) (new-expiry uint))
  (let ((boat (map-get? boats { boat-id: boat-id })))
    (match boat
      boat-record
      (begin
        (asserts! (is-eq (get owner boat-record) tx-sender) (err ERR-UNAUTHORIZED))
        (map-set boats
          { boat-id: boat-id }
          (merge boat-record { license-expiry: new-expiry })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-boat (boat-id uint))
  (let ((boat (map-get? boats { boat-id: boat-id })))
    (match boat
      boat-record
      (begin
        (asserts! (is-eq (get owner boat-record) tx-sender) (err ERR-UNAUTHORIZED))
        (map-set boats
          { boat-id: boat-id }
          (merge boat-record { is-active: false })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)
