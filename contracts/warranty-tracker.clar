;; Warranty Tracker Contract
;; Manages warranty information and resale value verification for vehicles

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-WARRANTY-NOT-FOUND (err u201))
(define-constant ERR-INVALID-DATA (err u202))
(define-constant ERR-WARRANTY-EXISTS (err u203))
(define-constant ERR-WARRANTY-EXPIRED (err u204))

;; Data variables
(define-data-var next-warranty-id uint u1)

;; Warranty information
(define-map warranties
  { warranty-id: uint }
  {
    vehicle-vin: (string-ascii 17),
    warranty-type: (string-ascii 30),
    provider: (string-ascii 50),
    start-date: uint,
    end-date: uint,
    max-mileage: uint,
    coverage-description: (string-ascii 200),
    created-by: principal,
    is-active: bool
  }
)

;; Vehicle warranty lookup
(define-map vehicle-warranties
  { vin: (string-ascii 17) }
  { warranty-ids: (list 10 uint) }
)

;; Warranty claims
(define-map warranty-claims
  { claim-id: uint }
  {
    warranty-id: uint,
    claim-date: uint,
    claim-amount: uint,
    description: (string-ascii 200),
    status: (string-ascii 20),
    approved-by: (optional principal)
  }
)

;; Resale value assessments
(define-map resale-assessments
  { vin: (string-ascii 17) }
  {
    assessed-value: uint,
    assessment-date: uint,
    mileage: uint,
    condition-rating: uint,
    warranty-impact: uint,
    assessor: principal
  }
)

;; Data variables for claims
(define-data-var next-claim-id uint u1)

;; Private functions
(define-private (validate-vin (vin (string-ascii 17)))
  (is-eq (len vin) u17)
)

(define-private (is-warranty-valid (warranty-id uint) (current-block uint) (current-mileage uint))
  (match (map-get? warranties { warranty-id: warranty-id })
    warranty-data 
      (and 
        (get is-active warranty-data)
        (< current-block (get end-date warranty-data))
        (< current-mileage (get max-mileage warranty-data))
      )
    false
  )
)

;; Public functions

;; Register a warranty
(define-public (register-warranty 
    (vehicle-vin (string-ascii 17))
    (warranty-type (string-ascii 30))
    (provider (string-ascii 50))
    (start-date uint)
    (end-date uint)
    (max-mileage uint)
    (coverage-description (string-ascii 200))
  )
  (let (
    (warranty-id (var-get next-warranty-id))
    (caller tx-sender)
  )
    ;; Validate input
    (asserts! (validate-vin vehicle-vin) ERR-INVALID-DATA)
    (asserts! (< start-date end-date) ERR-INVALID-DATA)
    (asserts! (> max-mileage u0) ERR-INVALID-DATA)
    
    ;; Store warranty data
    (map-set warranties
      { warranty-id: warranty-id }
      {
        vehicle-vin: vehicle-vin,
        warranty-type: warranty-type,
        provider: provider,
        start-date: start-date,
        end-date: end-date,
        max-mileage: max-mileage,
        coverage-description: coverage-description,
        created-by: caller,
        is-active: true
      }
    )
    
    ;; Update vehicle warranty list
    (match (map-get? vehicle-warranties { vin: vehicle-vin })
      existing-warranties
        (map-set vehicle-warranties 
          { vin: vehicle-vin }
          { warranty-ids: (unwrap-panic (as-max-len? (append (get warranty-ids existing-warranties) warranty-id) u10)) }
        )
      (map-set vehicle-warranties { vin: vehicle-vin } { warranty-ids: (list warranty-id) })
    )
    
    ;; Increment warranty ID
    (var-set next-warranty-id (+ warranty-id u1))
    
    (ok warranty-id)
  )
)

;; File warranty claim
(define-public (file-warranty-claim 
    (warranty-id uint)
    (claim-amount uint)
    (description (string-ascii 200))
  )
  (let (
    (claim-id (var-get next-claim-id))
    (caller tx-sender)
  )
    ;; Validate warranty exists and is active
    (asserts! (is-some (map-get? warranties { warranty-id: warranty-id })) ERR-WARRANTY-NOT-FOUND)
    
    ;; Store claim data
    (map-set warranty-claims
      { claim-id: claim-id }
      {
        warranty-id: warranty-id,
        claim-date: stacks-block-height,
        claim-amount: claim-amount,
        description: description,
        status: "pending",
        approved-by: none
      }
    )
    
    ;; Increment claim ID
    (var-set next-claim-id (+ claim-id u1))
    
    (ok claim-id)
  )
)

;; Process warranty claim (for warranty providers)
(define-public (process-claim (claim-id uint) (approved bool))
  (let (
    (caller tx-sender)
    (claim-data (unwrap! (map-get? warranty-claims { claim-id: claim-id }) ERR-WARRANTY-NOT-FOUND))
  )
    ;; Update claim status
    (map-set warranty-claims
      { claim-id: claim-id }
      (merge claim-data 
        { 
          status: (if approved "approved" "denied"),
          approved-by: (some caller)
        }
      )
    )
    
    (ok true)
  )
)

;; Void warranty
(define-public (void-warranty (warranty-id uint))
  (let (
    (caller tx-sender)
    (warranty-data (unwrap! (map-get? warranties { warranty-id: warranty-id }) ERR-WARRANTY-NOT-FOUND))
  )
    ;; Check authorization
    (asserts! (is-eq (get created-by warranty-data) caller) ERR-NOT-AUTHORIZED)
    
    ;; Deactivate warranty
    (map-set warranties
      { warranty-id: warranty-id }
      (merge warranty-data { is-active: false })
    )
    
    (ok true)
  )
)

;; Update resale value assessment
(define-public (update-resale-value 
    (vehicle-vin (string-ascii 17))
    (assessed-value uint)
    (mileage uint)
    (condition-rating uint)
    (warranty-impact uint)
  )
  (let (
    (caller tx-sender)
  )
    ;; Validate input
    (asserts! (validate-vin vehicle-vin) ERR-INVALID-DATA)
    (asserts! (<= condition-rating u10) ERR-INVALID-DATA)
    
    ;; Store assessment
    (map-set resale-assessments
      { vin: vehicle-vin }
      {
        assessed-value: assessed-value,
        assessment-date: stacks-block-height,
        mileage: mileage,
        condition-rating: condition-rating,
        warranty-impact: warranty-impact,
        assessor: caller
      }
    )
    
    (ok true)
  )
)

;; Read-only functions

;; Get warranty details
(define-read-only (get-warranty (warranty-id uint))
  (map-get? warranties { warranty-id: warranty-id })
)

;; Get vehicle warranties
(define-read-only (get-vehicle-warranties (vin (string-ascii 17)))
  (map-get? vehicle-warranties { vin: vin })
)

;; Get warranty claim
(define-read-only (get-warranty-claim (claim-id uint))
  (map-get? warranty-claims { claim-id: claim-id })
)

;; Get resale assessment
(define-read-only (get-resale-assessment (vin (string-ascii 17)))
  (map-get? resale-assessments { vin: vin })
)

;; Check if warranty is currently valid
(define-read-only (is-warranty-active (warranty-id uint) (current-mileage uint))
  (is-warranty-valid warranty-id stacks-block-height current-mileage)
)
