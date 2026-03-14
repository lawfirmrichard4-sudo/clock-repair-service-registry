;; title: clock_repair_service_registry
;; version: 1.0.0
;; summary: Smart contract for Clock Repair Service Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-SERVICE-CLOSED u503)

(define-data-var next-service-id uint u0)
(define-data-var total-repairs uint u0)

(define-map services
  { id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    location: (string-ascii 150),
    phone: (string-ascii 20),
    is-active: bool,
    rating: uint,
    total-jobs: uint,
    created-at: uint
  }
)

(define-map service-owners
  { owner: principal }
  { service-id: uint }
)

(define-map repairs
  { id: uint }
  {
    service-id: uint,
    customer: principal,
    clock-type: (string-ascii 50),
    status: (string-ascii 20),
    cost: uint,
    created-at: uint,
    completed-at: uint
  }
)

(define-map repair-ratings
  { repair-id: uint }
  { rating: uint, comment: (string-ascii 200) }
)

(define-public (register-service (name (string-ascii 100)) (location (string-ascii 150)) (phone (string-ascii 20)))
  (let
    (
      (service-id (var-get next-service-id))
      (caller tx-sender)
    )
    (match (map-get? service-owners { owner: caller })
      existing-service (err ERR-ALREADY-EXISTS)
      (begin
        (map-set services
          { id: service-id }
          {
            owner: caller,
            name: name,
            location: location,
            phone: phone,
            is-active: true,
            rating: u0,
            total-jobs: u0,
            created-at: burn-block-height
          }
        )
        (map-set service-owners { owner: caller } { service-id: service-id })
        (var-set next-service-id (+ service-id u1))
        (ok service-id)
      )
    )
  )
)

(define-public (create-repair-request (service-id uint) (clock-type (string-ascii 50)) (cost uint))
  (let
    (
      (caller tx-sender)
      (repair-id (var-get total-repairs))
    )
    (match (map-get? services { id: service-id })
      service
      (if (get is-active service)
        (begin
          (map-set repairs
            { id: repair-id }
            {
              service-id: service-id,
              customer: caller,
              clock-type: clock-type,
              status: "pending",
              cost: cost,
              created-at: burn-block-height,
              completed-at: u0
            }
          )
          (var-set total-repairs (+ repair-id u1))
          (ok repair-id)
        )
        (err ERR-SERVICE-CLOSED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-repair-status (repair-id uint) (new-status (string-ascii 20)))
  (let ((caller tx-sender))
    (match (map-get? repairs { id: repair-id })
      repair
      (match (map-get? services { id: (get service-id repair) })
        service
        (if (is-eq (get owner service) caller)
          (begin
            (map-set repairs
              { id: repair-id }
              (merge repair {
                status: new-status,
                completed-at: (if (is-eq new-status "completed") burn-block-height u0)
              })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
        (err ERR-NOT-FOUND)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (rate-repair (repair-id uint) (rating uint) (comment (string-ascii 200)))
  (if (or (> rating u5) (< rating u1))
    (err ERR-INVALID-INPUT)
    (match (map-get? repairs { id: repair-id })
      repair
      (if (is-eq (get customer repair) tx-sender)
        (begin
          (map-set repair-ratings
            { repair-id: repair-id }
            { rating: rating, comment: comment }
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-service)
  (let ((caller tx-sender))
    (match (map-get? service-owners { owner: caller })
      owner-record
      (let ((service-id (get service-id owner-record)))
        (match (map-get? services { id: service-id })
          service
          (begin
            (map-set services
              { id: service-id }
              (merge service { is-active: false })
            )
            (ok true)
          )
          (err ERR-NOT-FOUND)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-service (service-id uint))
  (map-get? services { id: service-id })
)

(define-read-only (get-repair (repair-id uint))
  (map-get? repairs { id: repair-id })
)

(define-read-only (get-service-by-owner (owner principal))
  (match (map-get? service-owners { owner: owner })
    owner-record (map-get? services { id: (get service-id owner-record) })
    none
  )
)
