
(define-constant err-unauthorized (err u1))
(define-constant err-franchise-not-found (err u2))
(define-constant err-invalid-status (err u3))

(define-data-var franchisor-counter uint u0)
(define-data-var franchisee-counter uint u0)
(define-data-var territory-counter uint u0)

(define-map franchisors
  { franchisor-id: uint }
  {
    name: (string-ascii 256),
    owner: principal,
    concept-packages: uint,
    active-territories: uint,
    registered-at: uint
  }
)

(define-map franchisees
  { franchisee-id: uint }
  {
    franchisor-id: uint,
    owner: principal,
    business-name: (string-ascii 256),
    status: (string-ascii 32),
    training-completed: bool,
    onboarded-at: uint
  }
)

(define-map territories
  { territory-id: uint }
  {
    franchisor-id: uint,
    franchisee-id: uint,
    territory-code: (string-ascii 64),
    region-description: (string-ascii 256),
    population-size: uint,
    is-active: bool
  }
)

(define-map training-programs
  { program-id: uint }
  {
    franchisor-id: uint,
    franchisee-id: uint,
    curriculum-version: uint,
    training-status: (string-ascii 32),
    started-at: uint,
    completed-at: uint
  }
)

(define-map support-services
  { service-id: uint }
  {
    franchisee-id: uint,
    service-type: (string-ascii 64),
    is-active: bool,
    last-service-date: uint,
    support-level: (string-ascii 32)
  }
)

(define-public (register-franchisor (name (string-ascii 256)))
  (let
    (
      (new-id (+ (var-get franchisor-counter) u1))
      (caller tx-sender)
    )
    (map-set franchisors
      { franchisor-id: new-id }
      {
        name: name,
        owner: caller,
        concept-packages: u0,
        active-territories: u0,
        registered-at: u0
      }
    )
    (var-set franchisor-counter new-id)
    (ok new-id)
  )
)

(define-public (onboard-franchisee (franchisor-id uint) (franchisee-principal principal) (business-name (string-ascii 256)))
  (let
    (
      (franchisor (map-get? franchisors { franchisor-id: franchisor-id }))
      (new-franchisee-id (+ (var-get franchisee-counter) u1))
    )
    (match franchisor
      franchisor-data
        (if (is-eq (get owner franchisor-data) tx-sender)
          (begin
            (map-set franchisees
              { franchisee-id: new-franchisee-id }
              {
                franchisor-id: franchisor-id,
                owner: franchisee-principal,
                business-name: business-name,
                status: "pending",
                training-completed: false,
                onboarded-at: u0
              }
            )
            (var-set franchisee-counter new-franchisee-id)
            (ok new-franchisee-id)
          )
          err-unauthorized
        )
      err-franchise-not-found
    )
  )
)

(define-public (assign-territory (franchisor-id uint) (franchisee-id uint) (territory-code (string-ascii 64)) (region (string-ascii 256)) (population uint))
  (let
    (
      (franchisor (map-get? franchisors { franchisor-id: franchisor-id }))
      (new-territory-id (+ (var-get territory-counter) u1))
    )
    (match franchisor
      franchisor-data
        (if (is-eq (get owner franchisor-data) tx-sender)
          (begin
            (map-set territories
              { territory-id: new-territory-id }
              {
                franchisor-id: franchisor-id,
                franchisee-id: franchisee-id,
                territory-code: territory-code,
                region-description: region,
                population-size: population,
                is-active: true
              }
            )
            (var-set territory-counter new-territory-id)
            (ok new-territory-id)
          )
          err-unauthorized
        )
      err-franchise-not-found
    )
  )
)

(define-public (start-training (franchisor-id uint) (franchisee-id uint) (curriculum-version uint))
  (let
    (
      (franchisor (map-get? franchisors { franchisor-id: franchisor-id }))
      (new-program-id (+ (var-get franchisee-counter) u1))
    )
    (match franchisor
      franchisor-data
        (if (is-eq (get owner franchisor-data) tx-sender)
          (begin
            (map-set training-programs
              { program-id: new-program-id }
              {
                franchisor-id: franchisor-id,
                franchisee-id: franchisee-id,
                curriculum-version: curriculum-version,
                training-status: "in-progress",
                started-at: u0,
                completed-at: u0
              }
            )
            (ok new-program-id)
          )
          err-unauthorized
        )
      err-franchise-not-found
    )
  )
)

(define-public (complete-training (program-id uint))
  (let ((program (map-get? training-programs { program-id: program-id })))
    (match program
      program-data
        (begin
          (map-set training-programs
            { program-id: program-id }
            (merge program-data
              {
                training-status: "completed",
                completed-at: u0
              }
            )
          )
          (ok true)
        )
      err-invalid-status
    )
  )
)

(define-public (activate-support-service (franchisee-id uint) (service-type (string-ascii 64)) (support-level (string-ascii 32)))
  (let
    (
      (new-service-id (+ (var-get territory-counter) u1))
    )
    (map-set support-services
      { service-id: new-service-id }
      {
        franchisee-id: franchisee-id,
        service-type: service-type,
        is-active: true,
        last-service-date: u0,
        support-level: support-level
      }
    )
    (ok new-service-id)
  )
)

(define-public (update-franchisee-status (franchisee-id uint) (new-status (string-ascii 32)))
  (let ((franchisee (map-get? franchisees { franchisee-id: franchisee-id })))
    (match franchisee
      franchisee-data
        (begin
          (map-set franchisees
            { franchisee-id: franchisee-id }
            (merge franchisee-data { status: new-status })
          )
          (ok true)
        )
      err-franchise-not-found
    )
  )
)

(define-read-only (get-franchisor-info (franchisor-id uint))
  (map-get? franchisors { franchisor-id: franchisor-id })
)

(define-read-only (get-franchisee-info (franchisee-id uint))
  (map-get? franchisees { franchisee-id: franchisee-id })
)

(define-read-only (get-territory-info (territory-id uint))
  (map-get? territories { territory-id: territory-id })
)

(define-read-only (get-training-program (program-id uint))
  (map-get? training-programs { program-id: program-id })
)

(define-read-only (get-support-service (service-id uint))
  (map-get? support-services { service-id: service-id })
)

(define-read-only (get-total-franchisors)
  (var-get franchisor-counter)
)

(define-read-only (get-total-franchisees)
  (var-get franchisee-counter)
)

