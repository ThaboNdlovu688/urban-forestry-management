;; Urban Tree Registry
;; Urban forestry management platform for tree tracking and environmental impact

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-health (err u104))

;; Tree health status
(define-constant health-excellent u5)
(define-constant health-good u4)
(define-constant health-fair u3)
(define-constant health-poor u2)
(define-constant health-critical u1)

;; Maintenance status
(define-constant maint-scheduled u1)
(define-constant maint-in-progress u2)
(define-constant maint-completed u3)
(define-constant maint-cancelled u4)

;; Data Variables
(define-data-var tree-id-nonce uint u0)
(define-data-var volunteer-id-nonce uint u0)
(define-data-var maintenance-id-nonce uint u0)
(define-data-var assessment-id-nonce uint u0)
(define-data-var total-trees uint u0)
(define-data-var total-volunteers uint u0)
(define-data-var total-carbon-offset uint u0)

;; Data Maps

;; Tree registry
(define-map trees
  { tree-id: uint }
  {
    species: (string-ascii 100),
    planted-by: principal,
    planted-at: uint,
    location-lat: (string-ascii 20),
    location-long: (string-ascii 20),
    current-health: uint,
    diameter-cm: uint,
    height-meters: uint,
    last-maintenance: uint,
    carbon-offset-kg: uint
  }
)

;; Volunteer registry
(define-map volunteers
  { volunteer: principal }
  {
    volunteer-id: uint,
    registered-at: uint,
    total-trees-planted: uint,
    total-maintenance-tasks: uint,
    total-volunteer-hours: uint,
    is-verified: bool,
    specialization: (string-ascii 100)
  }
)

;; Health assessments
(define-map health-assessments
  { assessment-id: uint }
  {
    tree-id: uint,
    assessor: principal,
    assessed-at: uint,
    health-score: uint,
    notes: (string-ascii 500),
    requires-intervention: bool,
    next-assessment-due: uint
  }
)

;; Maintenance records
(define-map maintenance-records
  { maintenance-id: uint }
  {
    tree-id: uint,
    task-type: (string-ascii 100),
    scheduled-at: uint,
    assigned-to: (optional principal),
    completed-at: uint,
    status: uint,
    notes: (string-ascii 500),
    hours-spent: uint
  }
)

;; Environmental impact tracking
(define-map environmental-metrics
  { metric-id: uint }
  {
    tree-id: uint,
    recorded-at: uint,
    carbon-sequestered-kg: uint,
    air-quality-improvement: uint,
    stormwater-absorbed-liters: uint,
    property-value-increase: uint
  }
)

;; Volunteer task assignments
(define-map volunteer-tasks
  { task-id: uint, volunteer: principal }
  {
    assigned-at: uint,
    completed: bool,
    hours-logged: uint,
    feedback: (string-ascii 300)
  }
)

;; Education events
(define-map education-events
  { event-id: uint }
  {
    organizer: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    scheduled-at: uint,
    max-participants: uint,
    current-participants: uint
  }
)

;; Tree sponsorships
(define-map tree-sponsors
  { tree-id: uint, sponsor: principal }
  {
    sponsored-at: uint,
    sponsorship-amount: uint,
    dedication-message: (string-ascii 200)
  }
)

;; Read-only functions

(define-read-only (get-tree (tree-id uint))
  (map-get? trees { tree-id: tree-id })
)

(define-read-only (get-volunteer (volunteer principal))
  (map-get? volunteers { volunteer: volunteer })
)

(define-read-only (get-health-assessment (assessment-id uint))
  (map-get? health-assessments { assessment-id: assessment-id })
)

(define-read-only (get-maintenance-record (maintenance-id uint))
  (map-get? maintenance-records { maintenance-id: maintenance-id })
)

(define-read-only (get-environmental-metric (metric-id uint))
  (map-get? environmental-metrics { metric-id: metric-id })
)

(define-read-only (get-tree-sponsor (tree-id uint) (sponsor principal))
  (map-get? tree-sponsors { tree-id: tree-id, sponsor: sponsor })
)

(define-read-only (get-total-trees)
  (var-get total-trees)
)

(define-read-only (get-total-volunteers)
  (var-get total-volunteers)
)

(define-read-only (get-total-carbon-offset)
  (var-get total-carbon-offset)
)

;; Public functions

;; Register tree
(define-public (register-tree (species (string-ascii 100)) (location-lat (string-ascii 20)) 
                              (location-long (string-ascii 20)) (diameter-cm uint) (height-meters uint))
  (let
    (
      (new-id (+ (var-get tree-id-nonce) u1))
      (volunteer-info (map-get? volunteers { volunteer: tx-sender }))
    )
    (map-set trees
      { tree-id: new-id }
      {
        species: species,
        planted-by: tx-sender,
        planted-at: stacks-block-height,
        location-lat: location-lat,
        location-long: location-long,
        current-health: health-excellent,
        diameter-cm: diameter-cm,
        height-meters: height-meters,
        last-maintenance: stacks-block-height,
        carbon-offset-kg: u0
      }
    )
    ;; Update volunteer stats if registered
    (match volunteer-info
      vol-data (map-set volunteers
        { volunteer: tx-sender }
        (merge vol-data { total-trees-planted: (+ (get total-trees-planted vol-data) u1) })
      )
      true
    )
    (var-set tree-id-nonce new-id)
    (var-set total-trees (+ (var-get total-trees) u1))
    (ok new-id)
  )
)

;; Register volunteer
(define-public (register-volunteer (specialization (string-ascii 100)))
  (let
    (
      (new-id (+ (var-get volunteer-id-nonce) u1))
    )
    (asserts! (is-none (map-get? volunteers { volunteer: tx-sender })) err-already-exists)
    (map-set volunteers
      { volunteer: tx-sender }
      {
        volunteer-id: new-id,
        registered-at: stacks-block-height,
        total-trees-planted: u0,
        total-maintenance-tasks: u0,
        total-volunteer-hours: u0,
        is-verified: false,
        specialization: specialization
      }
    )
    (var-set volunteer-id-nonce new-id)
    (var-set total-volunteers (+ (var-get total-volunteers) u1))
    (ok new-id)
  )
)

;; Record health assessment
(define-public (assess-tree-health (tree-id uint) (health-score uint) (notes (string-ascii 500)) 
                                    (requires-intervention bool) (next-assessment-due uint))
  (let
    (
      (new-id (+ (var-get assessment-id-nonce) u1))
      (tree-info (unwrap! (map-get? trees { tree-id: tree-id }) err-not-found))
      (volunteer-info (unwrap! (map-get? volunteers { volunteer: tx-sender }) err-not-found))
    )
    (asserts! (<= health-score health-excellent) err-invalid-health)
    (map-set health-assessments
      { assessment-id: new-id }
      {
        tree-id: tree-id,
        assessor: tx-sender,
        assessed-at: stacks-block-height,
        health-score: health-score,
        notes: notes,
        requires-intervention: requires-intervention,
        next-assessment-due: next-assessment-due
      }
    )
    (map-set trees
      { tree-id: tree-id }
      (merge tree-info { current-health: health-score })
    )
    (var-set assessment-id-nonce new-id)
    (ok new-id)
  )
)

;; Schedule maintenance
(define-public (schedule-maintenance (tree-id uint) (task-type (string-ascii 100)) 
                                     (scheduled-at uint) (assigned-to (optional principal)))
  (let
    (
      (new-id (+ (var-get maintenance-id-nonce) u1))
      (tree-info (unwrap! (map-get? trees { tree-id: tree-id }) err-not-found))
    )
    (map-set maintenance-records
      { maintenance-id: new-id }
      {
        tree-id: tree-id,
        task-type: task-type,
        scheduled-at: scheduled-at,
        assigned-to: assigned-to,
        completed-at: u0,
        status: maint-scheduled,
        notes: "",
        hours-spent: u0
      }
    )
    (var-set maintenance-id-nonce new-id)
    (ok new-id)
  )
)

;; Complete maintenance task
(define-public (complete-maintenance (maintenance-id uint) (notes (string-ascii 500)) (hours-spent uint))
  (let
    (
      (maint-info (unwrap! (map-get? maintenance-records { maintenance-id: maintenance-id }) err-not-found))
      (tree-info (unwrap! (map-get? trees { tree-id: (get tree-id maint-info) }) err-not-found))
      (volunteer-info (map-get? volunteers { volunteer: tx-sender }))
    )
    (map-set maintenance-records
      { maintenance-id: maintenance-id }
      (merge maint-info {
        completed-at: stacks-block-height,
        status: maint-completed,
        notes: notes,
        hours-spent: hours-spent
      })
    )
    (map-set trees
      { tree-id: (get tree-id maint-info) }
      (merge tree-info { last-maintenance: stacks-block-height })
    )
    ;; Update volunteer stats if registered
    (match volunteer-info
      vol-data (map-set volunteers
        { volunteer: tx-sender }
        (merge vol-data {
          total-maintenance-tasks: (+ (get total-maintenance-tasks vol-data) u1),
          total-volunteer-hours: (+ (get total-volunteer-hours vol-data) hours-spent)
        })
      )
      true
    )
    (ok true)
  )
)

;; Record environmental impact
(define-public (record-environmental-impact (tree-id uint) (metric-id uint) (carbon-sequestered-kg uint) 
                                            (air-quality-improvement uint) (stormwater-absorbed-liters uint) 
                                            (property-value-increase uint))
  (let
    (
      (tree-info (unwrap! (map-get? trees { tree-id: tree-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set environmental-metrics
      { metric-id: metric-id }
      {
        tree-id: tree-id,
        recorded-at: stacks-block-height,
        carbon-sequestered-kg: carbon-sequestered-kg,
        air-quality-improvement: air-quality-improvement,
        stormwater-absorbed-liters: stormwater-absorbed-liters,
        property-value-increase: property-value-increase
      }
    )
    (map-set trees
      { tree-id: tree-id }
      (merge tree-info { carbon-offset-kg: carbon-sequestered-kg })
    )
    (var-set total-carbon-offset (+ (var-get total-carbon-offset) carbon-sequestered-kg))
    (ok true)
  )
)

;; Sponsor tree
(define-public (sponsor-tree (tree-id uint) (amount uint) (dedication-message (string-ascii 200)))
  (let
    (
      (tree-info (unwrap! (map-get? trees { tree-id: tree-id }) err-not-found))
    )
    (asserts! (is-none (map-get? tree-sponsors { tree-id: tree-id, sponsor: tx-sender })) err-already-exists)
    (map-set tree-sponsors
      { tree-id: tree-id, sponsor: tx-sender }
      {
        sponsored-at: stacks-block-height,
        sponsorship-amount: amount,
        dedication-message: dedication-message
      }
    )
    (ok true)
  )
)

;; Verify volunteer
(define-public (verify-volunteer (volunteer principal))
  (let
    (
      (volunteer-info (unwrap! (map-get? volunteers { volunteer: volunteer }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set volunteers
      { volunteer: volunteer }
      (merge volunteer-info { is-verified: true })
    )
    (ok true)
  )
)

