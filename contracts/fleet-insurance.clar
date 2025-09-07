;; Commercial Vehicle Insurance Fleet Management Contract
;; Manages fleet coverage, driver monitoring, accident reporting, maintenance tracking, and safety programs

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u401))
(define-constant ERR-ALREADY-EXISTS (err u409))
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-INVALID-PARAMS (err u400))

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Data variables for tracking IDs
(define-data-var next-policy-id uint u1)
(define-data-var next-vehicle-id uint u1)
(define-data-var next-driver-id uint u1)
(define-data-var next-accident-id uint u1)
(define-data-var next-maintenance-id uint u1)

;; Fleet insurance policies
(define-map fleet-policies
  { policy-id: uint }
  {
    fleet-owner: principal,
    coverage-type: (string-ascii 50),
    premium-amount: uint,
    coverage-limit: uint,
    active: bool,
    created-at: uint
  }
)

;; Vehicle registration and details
(define-map fleet-vehicles
  { vehicle-id: uint }
  {
    policy-id: uint,
    vin: (string-ascii 17),
    make-model: (string-ascii 100),
    year: uint,
    license-plate: (string-ascii 20),
    vehicle-type: (string-ascii 50),
    active: bool,
    last-inspection: uint
  }
)

;; Driver profiles and monitoring
(define-map fleet-drivers
  { driver-id: uint }
  {
    policy-id: uint,
    driver-license: (string-ascii 20),
    name: (string-ascii 100),
    safety-score: uint,
    violations-count: uint,
    training-completed: bool,
    certified: bool,
    hire-date: uint
  }
)

;; Accident reports
(define-map accident-reports
  { accident-id: uint }
  {
    policy-id: uint,
    vehicle-id: uint,
    driver-id: uint,
    incident-date: uint,
    location: (string-ascii 200),
    damage-estimate: uint,
    severity: (string-ascii 20),
    claim-status: (string-ascii 30),
    reported-by: principal
  }
)

;; Maintenance records
(define-map maintenance-records
  { maintenance-id: uint }
  {
    vehicle-id: uint,
    service-type: (string-ascii 100),
    service-date: uint,
    mileage: uint,
    cost: uint,
    next-service-due: uint,
    performed-by: (string-ascii 100)
  }
)

;; Safety program participation
(define-map safety-programs
  { program-id: (string-ascii 50) }
  {
    program-name: (string-ascii 100),
    description: (string-ascii 200),
    premium-discount: uint,
    requirements: (string-ascii 300),
    active: bool
  }
)

;; Fleet policy enrollment in safety programs
(define-map policy-safety-enrollment
  { policy-id: uint, program-id: (string-ascii 50) }
  {
    enrolled: bool,
    enrollment-date: uint,
    compliance-score: uint
  }
)

;; Read-only functions

(define-read-only (get-fleet-policy (policy-id uint))
  (map-get? fleet-policies { policy-id: policy-id })
)

(define-read-only (get-vehicle (vehicle-id uint))
  (map-get? fleet-vehicles { vehicle-id: vehicle-id })
)

(define-read-only (get-driver (driver-id uint))
  (map-get? fleet-drivers { driver-id: driver-id })
)

(define-read-only (get-accident-report (accident-id uint))
  (map-get? accident-reports { accident-id: accident-id })
)

(define-read-only (get-maintenance-record (maintenance-id uint))
  (map-get? maintenance-records { maintenance-id: maintenance-id })
)

(define-read-only (get-safety-program (program-id (string-ascii 50)))
  (map-get? safety-programs { program-id: program-id })
)

(define-read-only (get-policy-safety-enrollment (policy-id uint) (program-id (string-ascii 50)))
  (map-get? policy-safety-enrollment { policy-id: policy-id, program-id: program-id })
)

(define-read-only (get-current-policy-id)
  (var-get next-policy-id)
)

;; Public functions

;; Create new fleet insurance policy
(define-public (create-fleet-policy (coverage-type (string-ascii 50)) (premium-amount uint) (coverage-limit uint))
  (let
    ((policy-id (var-get next-policy-id)))
    (asserts! (> premium-amount u0) ERR-INVALID-PARAMS)
    (asserts! (> coverage-limit u0) ERR-INVALID-PARAMS)
    (asserts! (> (len coverage-type) u0) ERR-INVALID-PARAMS)
    
    (map-set fleet-policies
      { policy-id: policy-id }
      {
        fleet-owner: tx-sender,
        coverage-type: coverage-type,
        premium-amount: premium-amount,
        coverage-limit: coverage-limit,
        active: true,
        created-at: stacks-block-height
      }
    )
    
    (var-set next-policy-id (+ policy-id u1))
    (ok policy-id)
  )
)

;; Register vehicle to fleet policy
(define-public (register-vehicle (policy-id uint) (vin (string-ascii 17)) (make-model (string-ascii 100)) (year uint) (license-plate (string-ascii 20)) (vehicle-type (string-ascii 50)))
  (let
    ((vehicle-id (var-get next-vehicle-id))
     (policy (unwrap! (map-get? fleet-policies { policy-id: policy-id }) ERR-NOT-FOUND)))
    
    (asserts! (is-eq (get fleet-owner policy) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (get active policy) ERR-INVALID-PARAMS)
    (asserts! (is-eq (len vin) u17) ERR-INVALID-PARAMS)
    (asserts! (> year u1900) ERR-INVALID-PARAMS)
    
    (map-set fleet-vehicles
      { vehicle-id: vehicle-id }
      {
        policy-id: policy-id,
        vin: vin,
        make-model: make-model,
        year: year,
        license-plate: license-plate,
        vehicle-type: vehicle-type,
        active: true,
        last-inspection: stacks-block-height
      }
    )
    
    (var-set next-vehicle-id (+ vehicle-id u1))
    (ok vehicle-id)
  )
)

;; Register driver to fleet policy
(define-public (register-driver (policy-id uint) (driver-license (string-ascii 20)) (name (string-ascii 100)))
  (let
    ((driver-id (var-get next-driver-id))
     (policy (unwrap! (map-get? fleet-policies { policy-id: policy-id }) ERR-NOT-FOUND)))
    
    (asserts! (is-eq (get fleet-owner policy) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (get active policy) ERR-INVALID-PARAMS)
    (asserts! (> (len driver-license) u0) ERR-INVALID-PARAMS)
    (asserts! (> (len name) u0) ERR-INVALID-PARAMS)
    
    (map-set fleet-drivers
      { driver-id: driver-id }
      {
        policy-id: policy-id,
        driver-license: driver-license,
        name: name,
        safety-score: u100,
        violations-count: u0,
        training-completed: false,
        certified: false,
        hire-date: stacks-block-height
      }
    )
    
    (var-set next-driver-id (+ driver-id u1))
    (ok driver-id)
  )
)

;; Report accident
(define-public (report-accident (policy-id uint) (vehicle-id uint) (driver-id uint) (location (string-ascii 200)) (damage-estimate uint) (severity (string-ascii 20)))
  (let
    ((accident-id (var-get next-accident-id))
     (policy (unwrap! (map-get? fleet-policies { policy-id: policy-id }) ERR-NOT-FOUND))
     (vehicle (unwrap! (map-get? fleet-vehicles { vehicle-id: vehicle-id }) ERR-NOT-FOUND))
     (driver (unwrap! (map-get? fleet-drivers { driver-id: driver-id }) ERR-NOT-FOUND)))
    
    (asserts! (is-eq (get fleet-owner policy) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get policy-id vehicle) policy-id) ERR-INVALID-PARAMS)
    (asserts! (is-eq (get policy-id driver) policy-id) ERR-INVALID-PARAMS)
    (asserts! (> (len location) u0) ERR-INVALID-PARAMS)
    
    (map-set accident-reports
      { accident-id: accident-id }
      {
        policy-id: policy-id,
        vehicle-id: vehicle-id,
        driver-id: driver-id,
        incident-date: stacks-block-height,
        location: location,
        damage-estimate: damage-estimate,
        severity: severity,
        claim-status: "REPORTED",
        reported-by: tx-sender
      }
    )
    
    (var-set next-accident-id (+ accident-id u1))
    (ok accident-id)
  )
)

;; Record maintenance
(define-public (record-maintenance (vehicle-id uint) (service-type (string-ascii 100)) (mileage uint) (cost uint) (next-service-due uint) (performed-by (string-ascii 100)))
  (let
    ((maintenance-id (var-get next-maintenance-id))
     (vehicle (unwrap! (map-get? fleet-vehicles { vehicle-id: vehicle-id }) ERR-NOT-FOUND))
     (policy (unwrap! (map-get? fleet-policies { policy-id: (get policy-id vehicle) }) ERR-NOT-FOUND)))
    
    (asserts! (is-eq (get fleet-owner policy) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (> (len service-type) u0) ERR-INVALID-PARAMS)
    (asserts! (> (len performed-by) u0) ERR-INVALID-PARAMS)
    
    (map-set maintenance-records
      { maintenance-id: maintenance-id }
      {
        vehicle-id: vehicle-id,
        service-type: service-type,
        service-date: stacks-block-height,
        mileage: mileage,
        cost: cost,
        next-service-due: next-service-due,
        performed-by: performed-by
      }
    )
    
    (var-set next-maintenance-id (+ maintenance-id u1))
    (ok maintenance-id)
  )
)

;; Create safety program (admin only)
(define-public (create-safety-program (program-id (string-ascii 50)) (program-name (string-ascii 100)) (description (string-ascii 200)) (premium-discount uint) (requirements (string-ascii 300)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (is-none (map-get? safety-programs { program-id: program-id })) ERR-ALREADY-EXISTS)
    (asserts! (> (len program-name) u0) ERR-INVALID-PARAMS)
    
    (map-set safety-programs
      { program-id: program-id }
      {
        program-name: program-name,
        description: description,
        premium-discount: premium-discount,
        requirements: requirements,
        active: true
      }
    )
    
    (ok true)
  )
)

;; Enroll fleet policy in safety program
(define-public (enroll-in-safety-program (policy-id uint) (program-id (string-ascii 50)))
  (let
    ((policy (unwrap! (map-get? fleet-policies { policy-id: policy-id }) ERR-NOT-FOUND))
     (program (unwrap! (map-get? safety-programs { program-id: program-id }) ERR-NOT-FOUND)))
    
    (asserts! (is-eq (get fleet-owner policy) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (get active program) ERR-INVALID-PARAMS)
    
    (map-set policy-safety-enrollment
      { policy-id: policy-id, program-id: program-id }
      {
        enrolled: true,
        enrollment-date: stacks-block-height,
        compliance-score: u0
      }
    )
    
    (ok true)
  )
)

;; Update driver safety score
(define-public (update-driver-safety-score (driver-id uint) (new-score uint) (violations-count uint))
  (let
    ((driver (unwrap! (map-get? fleet-drivers { driver-id: driver-id }) ERR-NOT-FOUND))
     (policy (unwrap! (map-get? fleet-policies { policy-id: (get policy-id driver) }) ERR-NOT-FOUND)))
    
    (asserts! (is-eq (get fleet-owner policy) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (<= new-score u100) ERR-INVALID-PARAMS)
    
    (map-set fleet-drivers
      { driver-id: driver-id }
      (merge driver {
        safety-score: new-score,
        violations-count: violations-count
      })
    )
    
    (ok true)
  )
)

;; Complete driver training
(define-public (complete-driver-training (driver-id uint))
  (let
    ((driver (unwrap! (map-get? fleet-drivers { driver-id: driver-id }) ERR-NOT-FOUND))
     (policy (unwrap! (map-get? fleet-policies { policy-id: (get policy-id driver) }) ERR-NOT-FOUND)))
    
    (asserts! (is-eq (get fleet-owner policy) tx-sender) ERR-NOT-AUTHORIZED)
    
    (map-set fleet-drivers
      { driver-id: driver-id }
      (merge driver {
        training-completed: true,
        certified: true
      })
    )
    
    (ok true)
  )
)


;; title: fleet-insurance
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

