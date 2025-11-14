;; MediWaste - Medical Waste Management Ledger
;; A comprehensive system for tracking medical waste from generation to disposal

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-status (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-invalid-waste-type (err u105))
(define-constant err-invalid-hazard-level (err u106))
(define-constant err-invalid-weight (err u107))
(define-constant err-facility-not-found (err u108))
(define-constant err-already-disposed (err u109))
(define-constant err-invalid-facility-type (err u110))

;; Waste status codes
(define-constant status-generated u1)
(define-constant status-collected u2)
(define-constant status-in-transit u3)
(define-constant status-disposed u4)

;; Data Variables
(define-data-var waste-id-nonce uint u0)
(define-data-var facility-id-nonce uint u0)
(define-data-var total-waste-weight uint u0)
(define-data-var total-disposed-weight uint u0)

;; Data Maps

;; Facility information
(define-map facilities
  { facility-id: uint }
  {
    name: (string-ascii 100),
    facility-type: (string-ascii 20),
    owner: principal,
    registered-at: uint,
    active: bool,
    waste-generated: uint,
    waste-disposed: uint
  }
)

;; Facility operators authorization
(define-map facility-operators
  { facility-id: uint, operator: principal }
  { authorized: bool }
)

;; Waste record - comprehensive tracking
(define-map waste-records
  { waste-id: uint }
  {
    facility-id: uint,
    waste-type: (string-ascii 50),
    weight: uint,
    hazard-level: uint,
    status: uint,
    generated-at: uint,
    generated-by: principal,
    collected-at: (optional uint),
    collected-by: (optional principal),
    transported-at: (optional uint),
    transporter: (optional principal),
    disposed-at: (optional uint),
    disposal-facility: (optional principal),
    disposal-method: (optional (string-ascii 50)),
    verified: bool
  }
)

;; Waste status history for audit trail
(define-map waste-status-history
  { waste-id: uint, status: uint }
  {
    updated-at: uint,
    updated-by: principal,
    notes: (string-ascii 200)
  }
)

;; Facility waste tracking
(define-map facility-waste-map
  { facility-id: uint, waste-id: uint }
  { exists: bool }
)

;; Principal to facility mapping
(define-map principal-facilities
  { owner: principal, facility-id: uint }
  { registered: bool }
)

;; Read-only functions

;; Get waste record by ID
(define-read-only (get-waste-record (waste-id uint))
  (map-get? waste-records { waste-id: waste-id })
)

;; Get facility information
(define-read-only (get-facility (facility-id uint))
  (map-get? facilities { facility-id: facility-id })
)

;; Get total waste count
(define-read-only (get-waste-count)
  (var-get waste-id-nonce)
)

;; Get total facility count
(define-read-only (get-facility-count)
  (var-get facility-id-nonce)
)

;; Get waste status
(define-read-only (get-waste-status (waste-id uint))
  (match (map-get? waste-records { waste-id: waste-id })
    record (ok (get status record))
    err-not-found
  )
)

;; Check if operator is authorized for facility
(define-read-only (is-facility-operator (facility-id uint) (operator principal))
  (default-to false 
    (get authorized 
      (map-get? facility-operators { facility-id: facility-id, operator: operator })
    )
  )
)

;; Get facility waste count
(define-read-only (get-facility-waste-count (facility-id uint))
  (match (map-get? facilities { facility-id: facility-id })
    facility (ok (get waste-generated facility))
    err-not-found
  )
)

;; Get total system waste weight
(define-read-only (get-total-waste-weight)
  (ok (var-get total-waste-weight))
)

;; Get total disposed waste weight
(define-read-only (get-total-disposed-weight)
  (ok (var-get total-disposed-weight))
)

;; Get waste status history
(define-read-only (get-waste-status-history (waste-id uint) (status uint))
  (map-get? waste-status-history { waste-id: waste-id, status: status })
)

;; Check if waste is verified
(define-read-only (is-waste-verified (waste-id uint))
  (match (map-get? waste-records { waste-id: waste-id })
    record (ok (get verified record))
    err-not-found
  )
)

;; Private functions

;; Validate waste type
(define-private (is-valid-waste-type (waste-type (string-ascii 50)))
  (or
    (is-eq waste-type "infectious")
    (or
      (is-eq waste-type "sharps")
      (or
        (is-eq waste-type "pharmaceutical")
        (or
          (is-eq waste-type "chemical")
          (or
            (is-eq waste-type "radioactive")
            (or
              (is-eq waste-type "pathological")
              (is-eq waste-type "general")
            )
          )
        )
      )
    )
  )
)

;; Validate hazard level (1-4)
(define-private (is-valid-hazard-level (level uint))
  (and (>= level u1) (<= level u4))
)

;; Validate facility type
(define-private (is-valid-facility-type (facility-type (string-ascii 20)))
  (or
    (is-eq facility-type "healthcare")
    (or
      (is-eq facility-type "disposal")
      (is-eq facility-type "transport")
    )
  )
)

;; Update facility waste statistics
(define-private (increment-facility-waste (facility-id uint))
  (match (map-get? facilities { facility-id: facility-id })
    facility
      (begin
        (map-set facilities
          { facility-id: facility-id }
          (merge facility { waste-generated: (+ (get waste-generated facility) u1) })
        )
        (ok true)
      )
    err-not-found
  )
)

;; Public functions

;; Register a new facility
(define-public (register-facility (name (string-ascii 100)) (facility-type (string-ascii 20)))
  (let
    (
      (new-facility-id (+ (var-get facility-id-nonce) u1))
    )
    (asserts! (is-valid-facility-type facility-type) err-invalid-facility-type)
    (asserts! (> (len name) u0) err-invalid-facility-type)
    
    (map-set facilities
      { facility-id: new-facility-id }
      {
        name: name,
        facility-type: facility-type,
        owner: tx-sender,
        registered-at: stacks-block-height,
        active: true,
        waste-generated: u0,
        waste-disposed: u0
      }
    )
    
    (map-set principal-facilities
      { owner: tx-sender, facility-id: new-facility-id }
      { registered: true }
    )
    
    (map-set facility-operators
      { facility-id: new-facility-id, operator: tx-sender }
      { authorized: true }
    )
    
    (var-set facility-id-nonce new-facility-id)
    (ok new-facility-id)
  )
)

;; Add authorized operator to facility
(define-public (add-facility-operator (facility-id uint) (operator principal))
  (let
    (
      (facility (unwrap! (map-get? facilities { facility-id: facility-id }) err-facility-not-found))
    )
    (asserts! (is-eq tx-sender (get owner facility)) err-unauthorized)
    
    (map-set facility-operators
      { facility-id: facility-id, operator: operator }
      { authorized: true }
    )
    (ok true)
  )
)

;; Register new medical waste
(define-public (register-waste 
  (facility-id uint) 
  (waste-type (string-ascii 50)) 
  (weight uint) 
  (hazard-level uint))
  (let
    (
      (new-waste-id (+ (var-get waste-id-nonce) u1))
      (facility (unwrap! (map-get? facilities { facility-id: facility-id }) err-facility-not-found))
    )
    ;; Validations
    (asserts! (is-valid-waste-type waste-type) err-invalid-waste-type)
    (asserts! (is-valid-hazard-level hazard-level) err-invalid-hazard-level)
    (asserts! (> weight u0) err-invalid-weight)
    (asserts! (or 
      (is-eq tx-sender (get owner facility))
      (is-facility-operator facility-id tx-sender)
    ) err-unauthorized)
    
    ;; Create waste record
    (map-set waste-records
      { waste-id: new-waste-id }
      {
        facility-id: facility-id,
        waste-type: waste-type,
        weight: weight,
        hazard-level: hazard-level,
        status: status-generated,
        generated-at: stacks-block-height,
        generated-by: tx-sender,
        collected-at: none,
        collected-by: none,
        transported-at: none,
        transporter: none,
        disposed-at: none,
        disposal-facility: none,
        disposal-method: none,
        verified: false
      }
    )
    
    ;; Record status history
    (map-set waste-status-history
      { waste-id: new-waste-id, status: status-generated }
      {
        updated-at: stacks-block-height,
        updated-by: tx-sender,
        notes: "Waste generated and registered"
      }
    )
    
    ;; Link waste to facility
    (map-set facility-waste-map
      { facility-id: facility-id, waste-id: new-waste-id }
      { exists: true }
    )
    
    ;; Update statistics
    (unwrap! (increment-facility-waste facility-id) err-not-found)
    (var-set waste-id-nonce new-waste-id)
    (var-set total-waste-weight (+ (var-get total-waste-weight) weight))
    
    (ok new-waste-id)
  )
)

;; Collect waste for transport
(define-public (collect-waste (waste-id uint) (collector principal))
  (let
    (
      (waste (unwrap! (map-get? waste-records { waste-id: waste-id }) err-not-found))
      (facility (unwrap! (map-get? facilities { facility-id: (get facility-id waste) }) err-facility-not-found))
    )
    ;; Validations
    (asserts! (is-eq (get status waste) status-generated) err-invalid-status)
    (asserts! (or
      (is-eq tx-sender (get owner facility))
      (is-facility-operator (get facility-id waste) tx-sender)
    ) err-unauthorized)
    
    ;; Update waste record
    (map-set waste-records
      { waste-id: waste-id }
      (merge waste {
        status: status-collected,
        collected-at: (some stacks-block-height),
        collected-by: (some collector)
      })
    )
    
    ;; Record status history
    (map-set waste-status-history
      { waste-id: waste-id, status: status-collected }
      {
        updated-at: stacks-block-height,
        updated-by: tx-sender,
        notes: "Waste collected for transport"
      }
    )
    
    (ok true)
  )
)

;; Transport waste
(define-public (transport-waste (waste-id uint) (transporter principal))
  (let
    (
      (waste (unwrap! (map-get? waste-records { waste-id: waste-id }) err-not-found))
    )
    ;; Validations
    (asserts! (is-eq (get status waste) status-collected) err-invalid-status)
    
    ;; Update waste record
    (map-set waste-records
      { waste-id: waste-id }
      (merge waste {
        status: status-in-transit,
        transported-at: (some stacks-block-height),
        transporter: (some transporter)
      })
    )
    
    ;; Record status history
    (map-set waste-status-history
      { waste-id: waste-id, status: status-in-transit }
      {
        updated-at: stacks-block-height,
        updated-by: tx-sender,
        notes: "Waste in transit to disposal facility"
      }
    )
    
    (ok true)
  )
)

;; Dispose waste with verification
(define-public (dispose-waste 
  (waste-id uint) 
  (disposal-facility principal) 
  (disposal-method (string-ascii 50)))
  (let
    (
      (waste (unwrap! (map-get? waste-records { waste-id: waste-id }) err-not-found))
    )
    ;; Validations
    (asserts! (is-eq (get status waste) status-in-transit) err-invalid-status)
    (asserts! (not (is-eq (get status waste) status-disposed)) err-already-disposed)
    
    ;; Update waste record
    (map-set waste-records
      { waste-id: waste-id }
      (merge waste {
        status: status-disposed,
        disposed-at: (some stacks-block-height),
        disposal-facility: (some disposal-facility),
        disposal-method: (some disposal-method),
        verified: true
      })
    )
    
    ;; Record status history
    (map-set waste-status-history
      { waste-id: waste-id, status: status-disposed }
      {
        updated-at: stacks-block-height,
        updated-by: tx-sender,
        notes: "Waste disposed and verified"
      }
    )
    
    ;; Update statistics
    (var-set total-disposed-weight (+ (var-get total-disposed-weight) (get weight waste)))
    
    (ok true)
  )
)

;; Update waste status (for manual corrections by authorized personnel)
(define-public (update-waste-status (waste-id uint) (new-status uint) (notes (string-ascii 200)))
  (let
    (
      (waste (unwrap! (map-get? waste-records { waste-id: waste-id }) err-not-found))
      (facility (unwrap! (map-get? facilities { facility-id: (get facility-id waste) }) err-facility-not-found))
    )
    ;; Validations
    (asserts! (or
      (is-eq tx-sender (get owner facility))
      (is-eq tx-sender contract-owner)
    ) err-unauthorized)
    (asserts! (and (>= new-status u1) (<= new-status u4)) err-invalid-status)
    
    ;; Update waste record
    (map-set waste-records
      { waste-id: waste-id }
      (merge waste { status: new-status })
    )
    
    ;; Record status history
    (map-set waste-status-history
      { waste-id: waste-id, status: new-status }
      {
        updated-at: stacks-block-height,
        updated-by: tx-sender,
        notes: notes
      }
    )
    
    (ok true)
  )
)

;; Deactivate facility
(define-public (deactivate-facility (facility-id uint))
  (let
    (
      (facility (unwrap! (map-get? facilities { facility-id: facility-id }) err-facility-not-found))
    )
    (asserts! (or
      (is-eq tx-sender (get owner facility))
      (is-eq tx-sender contract-owner)
    ) err-unauthorized)
    
    (map-set facilities
      { facility-id: facility-id }
      (merge facility { active: false })
    )
    
    (ok true)
  )
)

;; Reactivate facility
(define-public (reactivate-facility (facility-id uint))
  (let
    (
      (facility (unwrap! (map-get? facilities { facility-id: facility-id }) err-facility-not-found))
    )
    (asserts! (or
      (is-eq tx-sender (get owner facility))
      (is-eq tx-sender contract-owner)
    ) err-unauthorized)
    
    (map-set facilities
      { facility-id: facility-id }
      (merge facility { active: true })
    )
    
    (ok true)
  )
)

;; title: mediwaste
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

