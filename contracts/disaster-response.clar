;; Emergency Management Coordination Smart Contract
;; Manages disaster response operations including resource allocation, volunteer coordination, shelter management, and recovery tracking

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_INVALID_STATUS (err u102))
(define-constant ERR_INSUFFICIENT_RESOURCES (err u103))
(define-constant ERR_ALREADY_EXISTS (err u104))

;; Data Variables
(define-data-var next-incident-id uint u1)
(define-data-var next-volunteer-id uint u1)
(define-data-var next-shelter-id uint u1)
(define-data-var next-resource-id uint u1)

;; Data Maps
(define-map incidents uint {
  title: (string-ascii 100),
  location: (string-ascii 100),
  severity: (string-ascii 20),
  status: (string-ascii 20),
  coordinator: principal,
  created-at: uint,
  resources-needed: uint,
  volunteers-assigned: uint
})

(define-map volunteers uint {
  address: principal,
  name: (string-ascii 50),
  skills: (string-ascii 100),
  availability: bool,
  current-incident: (optional uint),
  hours-logged: uint,
  certification: (string-ascii 50)
})

(define-map shelters uint {
  name: (string-ascii 100),
  location: (string-ascii 100),
  capacity: uint,
  current-occupancy: uint,
  status: (string-ascii 20),
  manager: principal,
  resources-available: uint
})

(define-map resources uint {
  item-type: (string-ascii 50),
  quantity: uint,
  location: (string-ascii 100),
  status: (string-ascii 20),
  allocated-to: (optional uint),
  priority-level: uint
})

(define-map resource-allocations {
  incident-id: uint,
  resource-id: uint
} {
  quantity-allocated: uint,
  allocated-at: uint,
  status: (string-ascii 20)
})

;; Private Functions
(define-private (is-coordinator (incident-id uint) (user principal))
  (match (map-get? incidents incident-id)
    incident (is-eq (get coordinator incident) user)
    false
  )
)

(define-private (calculate-severity-score (severity (string-ascii 20)))
  (if (is-eq severity "critical")
    u5
    (if (is-eq severity "high")
      u4
      (if (is-eq severity "medium")
        u3
        (if (is-eq severity "low")
          u2
          u1
        )
      )
    )
  )
)

;; Public Functions
(define-public (report-incident (title (string-ascii 100)) (location (string-ascii 100)) (severity (string-ascii 20)))
  (let (
    (incident-id (var-get next-incident-id))
    (severity-score (calculate-severity-score severity))
  )
  (map-set incidents incident-id {
    title: title,
    location: location,
    severity: severity,
    status: "active",
    coordinator: tx-sender,
    created-at: u1,
    resources-needed: (* severity-score u10),
    volunteers-assigned: u0
  })
  (var-set next-incident-id (+ incident-id u1))
  (ok incident-id)
  )
)

(define-public (register-volunteer (name (string-ascii 50)) (skills (string-ascii 100)) (certification (string-ascii 50)))
  (let ((volunteer-id (var-get next-volunteer-id)))
    (map-set volunteers volunteer-id {
      address: tx-sender,
      name: name,
      skills: skills,
      availability: true,
      current-incident: none,
      hours-logged: u0,
      certification: certification
    })
    (var-set next-volunteer-id (+ volunteer-id u1))
    (ok volunteer-id)
  )
)

(define-public (assign-volunteer-to-incident (volunteer-id uint) (incident-id uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (let (
      (volunteer (unwrap! (map-get? volunteers volunteer-id) ERR_NOT_FOUND))
      (incident (unwrap! (map-get? incidents incident-id) ERR_NOT_FOUND))
    )
    (asserts! (get availability volunteer) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status incident) "active") ERR_INVALID_STATUS)
    (map-set volunteers volunteer-id (merge volunteer {
      availability: false,
      current-incident: (some incident-id)
    }))
    (map-set incidents incident-id (merge incident {
      volunteers-assigned: (+ (get volunteers-assigned incident) u1)
    }))
    (ok true)
    )
  )
)

(define-public (setup-shelter (name (string-ascii 100)) (location (string-ascii 100)) (capacity uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (let ((shelter-id (var-get next-shelter-id)))
      (map-set shelters shelter-id {
        name: name,
        location: location,
        capacity: capacity,
        current-occupancy: u0,
        status: "operational",
        manager: tx-sender,
        resources-available: u100
      })
      (var-set next-shelter-id (+ shelter-id u1))
      (ok shelter-id)
    )
  )
)

(define-public (update-shelter-occupancy (shelter-id uint) (new-occupancy uint))
  (let ((shelter (unwrap! (map-get? shelters shelter-id) ERR_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get manager shelter)) ERR_NOT_AUTHORIZED)
    (asserts! (<= new-occupancy (get capacity shelter)) ERR_INSUFFICIENT_RESOURCES)
    (map-set shelters shelter-id (merge shelter {
      current-occupancy: new-occupancy
    }))
    (ok true)
  )
)

(define-public (add-resource (item-type (string-ascii 50)) (quantity uint) (location (string-ascii 100)) (priority-level uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (let ((resource-id (var-get next-resource-id)))
      (map-set resources resource-id {
        item-type: item-type,
        quantity: quantity,
        location: location,
        status: "available",
        allocated-to: none,
        priority-level: priority-level
      })
      (var-set next-resource-id (+ resource-id u1))
      (ok resource-id)
    )
  )
)

(define-public (allocate-resource (resource-id uint) (incident-id uint) (quantity uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (let (
      (resource (unwrap! (map-get? resources resource-id) ERR_NOT_FOUND))
      (incident (unwrap! (map-get? incidents incident-id) ERR_NOT_FOUND))
    )
    (asserts! (>= (get quantity resource) quantity) ERR_INSUFFICIENT_RESOURCES)
    (asserts! (is-eq (get status resource) "available") ERR_INVALID_STATUS)
    (map-set resources resource-id (merge resource {
      quantity: (- (get quantity resource) quantity),
      allocated-to: (some incident-id),
      status: (if (is-eq (- (get quantity resource) quantity) u0) "depleted" "available")
    }))
    (map-set resource-allocations { incident-id: incident-id, resource-id: resource-id } {
      quantity-allocated: quantity,
      allocated-at: u1,
      status: "allocated"
    })
    (ok true)
    )
  )
)

(define-public (update-incident-status (incident-id uint) (new-status (string-ascii 20)))
  (let ((incident (unwrap! (map-get? incidents incident-id) ERR_NOT_FOUND)))
    (asserts! (is-coordinator incident-id tx-sender) ERR_NOT_AUTHORIZED)
    (map-set incidents incident-id (merge incident {
      status: new-status
    }))
    (ok true)
  )
)

(define-public (log-volunteer-hours (volunteer-id uint) (hours uint))
  (let ((volunteer (unwrap! (map-get? volunteers volunteer-id) ERR_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get address volunteer)) ERR_NOT_AUTHORIZED)
    (map-set volunteers volunteer-id (merge volunteer {
      hours-logged: (+ (get hours-logged volunteer) hours)
    }))
    (ok true)
  )
)

(define-public (release-volunteer (volunteer-id uint))
  (let ((volunteer (unwrap! (map-get? volunteers volunteer-id) ERR_NOT_FOUND)))
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (map-set volunteers volunteer-id (merge volunteer {
      availability: true,
      current-incident: none
    }))
    (ok true)
  )
)

;; Read-Only Functions
(define-read-only (get-incident (incident-id uint))
  (map-get? incidents incident-id)
)

(define-read-only (get-volunteer (volunteer-id uint))
  (map-get? volunteers volunteer-id)
)

(define-read-only (get-shelter (shelter-id uint))
  (map-get? shelters shelter-id)
)

(define-read-only (get-resource (resource-id uint))
  (map-get? resources resource-id)
)

(define-read-only (get-resource-allocation (incident-id uint) (resource-id uint))
  (map-get? resource-allocations { incident-id: incident-id, resource-id: resource-id })
)
