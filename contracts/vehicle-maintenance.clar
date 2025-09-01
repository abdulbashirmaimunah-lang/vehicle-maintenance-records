;; Vehicle Maintenance Records Contract
;; Manages automotive service history with repair records and service tracking

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-VEHICLE-NOT-FOUND (err u101))
(define-constant ERR-INVALID-DATA (err u102))
(define-constant ERR-RECORD-EXISTS (err u103))

;; Data variables
(define-data-var next-vehicle-id uint u1)
(define-data-var next-record-id uint u1)

;; Vehicle registration data
(define-map vehicles
  { vehicle-id: uint }
  {
    owner: principal,
    vin: (string-ascii 17),
    make: (string-ascii 20),
    model: (string-ascii 20),
    year: uint,
    created-at: uint
  }
)

;; Maintenance records data
(define-map maintenance-records
  { record-id: uint }
  {
    vehicle-id: uint,
    service-type: (string-ascii 50),
    description: (string-ascii 200),
    cost: uint,
    mileage: uint,
    service-date: uint,
    shop-name: (string-ascii 50),
    authorized-by: principal
  }
)

;; Vehicle ownership lookup
(define-map vehicle-ownership
  { vin: (string-ascii 17) }
  { vehicle-id: uint }
)

;; Owner vehicle count
(define-map owner-vehicle-count
  { owner: principal }
  { count: uint }
)

;; Private functions
(define-private (validate-vin (vin (string-ascii 17)))
  (is-eq (len vin) u17)
)

(define-private (is-vehicle-owner (vehicle-id uint) (caller principal))
  (match (map-get? vehicles { vehicle-id: vehicle-id })
    vehicle-data (is-eq (get owner vehicle-data) caller)
    false
  )
)

;; Public functions

;; Register a new vehicle
(define-public (register-vehicle (vin (string-ascii 17)) (make (string-ascii 20)) (model (string-ascii 20)) (year uint))
  (let (
    (vehicle-id (var-get next-vehicle-id))
    (caller tx-sender)
  )
    ;; Validate input
    (asserts! (validate-vin vin) ERR-INVALID-DATA)
    (asserts! (> year u1900) ERR-INVALID-DATA)
    (asserts! (< year u2100) ERR-INVALID-DATA)
    (asserts! (is-none (map-get? vehicle-ownership { vin: vin })) ERR-RECORD-EXISTS)
    
    ;; Store vehicle data
    (map-set vehicles
      { vehicle-id: vehicle-id }
      {
        owner: caller,
        vin: vin,
        make: make,
        model: model,
        year: year,
        created-at: stacks-block-height
      }
    )
    
    ;; Create ownership mapping
    (map-set vehicle-ownership { vin: vin } { vehicle-id: vehicle-id })
    
    ;; Update owner count
    (match (map-get? owner-vehicle-count { owner: caller })
      existing-count 
        (map-set owner-vehicle-count { owner: caller } { count: (+ (get count existing-count) u1) })
      (map-set owner-vehicle-count { owner: caller } { count: u1 })
    )
    
    ;; Increment next vehicle ID
    (var-set next-vehicle-id (+ vehicle-id u1))
    
    (ok vehicle-id)
  )
)

;; Add maintenance record
(define-public (add-maintenance-record 
    (vehicle-id uint)
    (service-type (string-ascii 50))
    (description (string-ascii 200))
    (cost uint)
    (mileage uint)
    (service-date uint)
    (shop-name (string-ascii 50))
  )
  (let (
    (record-id (var-get next-record-id))
    (caller tx-sender)
  )
    ;; Validate vehicle exists and caller is owner
    (asserts! (is-some (map-get? vehicles { vehicle-id: vehicle-id })) ERR-VEHICLE-NOT-FOUND)
    (asserts! (is-vehicle-owner vehicle-id caller) ERR-NOT-AUTHORIZED)
    
    ;; Store maintenance record
    (map-set maintenance-records
      { record-id: record-id }
      {
        vehicle-id: vehicle-id,
        service-type: service-type,
        description: description,
        cost: cost,
        mileage: mileage,
        service-date: service-date,
        shop-name: shop-name,
        authorized-by: caller
      }
    )
    
    ;; Increment next record ID
    (var-set next-record-id (+ record-id u1))
    
    (ok record-id)
  )
)

;; Transfer vehicle ownership
(define-public (transfer-ownership (vehicle-id uint) (new-owner principal))
  (let (
    (caller tx-sender)
    (vehicle-data (unwrap! (map-get? vehicles { vehicle-id: vehicle-id }) ERR-VEHICLE-NOT-FOUND))
  )
    ;; Check authorization
    (asserts! (is-eq (get owner vehicle-data) caller) ERR-NOT-AUTHORIZED)
    
    ;; Update vehicle owner
    (map-set vehicles
      { vehicle-id: vehicle-id }
      (merge vehicle-data { owner: new-owner })
    )
    
    ;; Update old owner count
    (match (map-get? owner-vehicle-count { owner: caller })
      existing-count 
        (map-set owner-vehicle-count { owner: caller } { count: (- (get count existing-count) u1) })
      true
    )
    
    ;; Update new owner count
    (match (map-get? owner-vehicle-count { owner: new-owner })
      existing-count 
        (map-set owner-vehicle-count { owner: new-owner } { count: (+ (get count existing-count) u1) })
      (map-set owner-vehicle-count { owner: new-owner } { count: u1 })
    )
    
    (ok true)
  )
)

;; Read-only functions

;; Get vehicle details
(define-read-only (get-vehicle (vehicle-id uint))
  (map-get? vehicles { vehicle-id: vehicle-id })
)

;; Get vehicle by VIN
(define-read-only (get-vehicle-by-vin (vin (string-ascii 17)))
  (match (map-get? vehicle-ownership { vin: vin })
    ownership-data (map-get? vehicles { vehicle-id: (get vehicle-id ownership-data) })
    none
  )
)

;; Get maintenance record
(define-read-only (get-maintenance-record (record-id uint))
  (map-get? maintenance-records { record-id: record-id })
)

;; Get owner vehicle count
(define-read-only (get-owner-vehicle-count (owner principal))
  (default-to u0 (get count (map-get? owner-vehicle-count { owner: owner })))
)
