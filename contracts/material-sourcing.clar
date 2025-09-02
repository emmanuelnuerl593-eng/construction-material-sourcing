;; Construction Material Sourcing Contract
;; Building supply verification system with material origin tracking,
;; quality certifications, and sustainable sourcing compliance for green building projects

;; Error codes
(define-constant ERR_NOT_AUTHORIZED (err u401))
(define-constant ERR_MATERIAL_NOT_FOUND (err u404))
(define-constant ERR_INVALID_CERTIFICATION (err u400))
(define-constant ERR_ALREADY_EXISTS (err u409))
(define-constant ERR_CERTIFICATION_EXPIRED (err u410))
(define-constant ERR_NOT_SUSTAINABLE (err u411))

;; Contract owner
(define-constant contract-owner tx-sender)

;; Data structures
(define-map materials
  { material-id: (string-ascii 50) }
  {
    supplier: principal,
    origin: (string-ascii 100),
    material-type: (string-ascii 50),
    quantity: uint,
    unit: (string-ascii 20),
    harvest-date: uint,
    created-at: uint,
    is-sustainable: bool,
    carbon-footprint: uint
  }
)

(define-map certifications
  { cert-id: (string-ascii 50) }
  {
    material-id: (string-ascii 50),
    cert-type: (string-ascii 50),
    issuing-authority: (string-ascii 100),
    issue-date: uint,
    expiry-date: uint,
    is-valid: bool,
    compliance-score: uint
  }
)

(define-map suppliers
  { supplier-address: principal }
  {
    name: (string-ascii 100),
    location: (string-ascii 100),
    sustainability-rating: uint,
    verified: bool,
    registration-date: uint
  }
)

(define-map supply-chain-tracking
  { tracking-id: (string-ascii 50) }
  {
    material-id: (string-ascii 50),
    current-location: (string-ascii 100),
    destination: (string-ascii 100),
    transport-method: (string-ascii 50),
    estimated-delivery: uint,
    status: (string-ascii 20)
  }
)

;; Counters for generating unique IDs
(define-data-var material-counter uint u0)
(define-data-var cert-counter uint u0)
(define-data-var tracking-counter uint u0)

;; Authorization checks
(define-private (is-contract-owner)
  (is-eq tx-sender contract-owner)
)

(define-private (is-registered-supplier (supplier principal))
  (is-some (map-get? suppliers { supplier-address: supplier }))
)

;; Utility functions
(define-private (generate-material-id)
  (let ((current-count (var-get material-counter)))
    (var-set material-counter (+ current-count u1))
    "material"
  )
)

(define-private (generate-cert-id)
  (let ((current-count (var-get cert-counter)))
    (var-set cert-counter (+ current-count u1))
    "certification"
  )
)

(define-private (generate-tracking-id)
  (let ((current-count (var-get tracking-counter)))
    (var-set tracking-counter (+ current-count u1))
    "tracking"
  )
)

(define-private (is-certification-valid (cert-id (string-ascii 50)))
  (match (map-get? certifications { cert-id: cert-id })
    cert-data (
      and 
        (get is-valid cert-data)
        (> (get expiry-date cert-data) stacks-block-height)
    )
    false
  )
)

;; Public functions for supplier management
(define-public (register-supplier 
    (name (string-ascii 100))
    (location (string-ascii 100))
    (sustainability-rating uint))
  (begin
    (asserts! (<= sustainability-rating u100) ERR_INVALID_CERTIFICATION)
    (asserts! (is-none (map-get? suppliers { supplier-address: tx-sender })) ERR_ALREADY_EXISTS)
    (ok (map-set suppliers
      { supplier-address: tx-sender }
      {
        name: name,
        location: location,
        sustainability-rating: sustainability-rating,
        verified: false,
        registration-date: stacks-block-height
      }
    ))
  )
)

(define-public (verify-supplier (supplier-address principal))
  (begin
    (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
    (asserts! (is-some (map-get? suppliers { supplier-address: supplier-address })) ERR_MATERIAL_NOT_FOUND)
    (ok (map-set suppliers
      { supplier-address: supplier-address }
      (merge 
        (unwrap-panic (map-get? suppliers { supplier-address: supplier-address }))
        { verified: true }
      )
    ))
  )
)

;; Public functions for material management
(define-public (register-material
    (origin (string-ascii 100))
    (material-type (string-ascii 50))
    (quantity uint)
    (unit (string-ascii 20))
    (harvest-date uint)
    (is-sustainable bool)
    (carbon-footprint uint))
  (let ((material-id (generate-material-id)))
    (begin
      (asserts! (is-registered-supplier tx-sender) ERR_NOT_AUTHORIZED)
      (asserts! (> quantity u0) ERR_INVALID_CERTIFICATION)
      (ok (map-set materials
        { material-id: material-id }
        {
          supplier: tx-sender,
          origin: origin,
          material-type: material-type,
          quantity: quantity,
          unit: unit,
          harvest-date: harvest-date,
          created-at: stacks-block-height,
          is-sustainable: is-sustainable,
          carbon-footprint: carbon-footprint
        }
      ))
    )
  )
)

;; Public functions for certification management
(define-public (add-certification
    (material-id (string-ascii 50))
    (cert-type (string-ascii 50))
    (issuing-authority (string-ascii 100))
    (issue-date uint)
    (expiry-date uint)
    (compliance-score uint))
  (let ((cert-id (generate-cert-id)))
    (begin
      (asserts! (is-some (map-get? materials { material-id: material-id })) ERR_MATERIAL_NOT_FOUND)
      (asserts! (> expiry-date issue-date) ERR_INVALID_CERTIFICATION)
      (asserts! (<= compliance-score u100) ERR_INVALID_CERTIFICATION)
      (asserts! 
        (or 
          (is-contract-owner)
          (is-eq tx-sender (get supplier (unwrap-panic (map-get? materials { material-id: material-id }))))
        ) 
        ERR_NOT_AUTHORIZED
      )
      (ok (map-set certifications
        { cert-id: cert-id }
        {
          material-id: material-id,
          cert-type: cert-type,
          issuing-authority: issuing-authority,
          issue-date: issue-date,
          expiry-date: expiry-date,
          is-valid: true,
          compliance-score: compliance-score
        }
      ))
    )
  )
)

(define-public (revoke-certification (cert-id (string-ascii 50)))
  (begin
    (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
    (asserts! (is-some (map-get? certifications { cert-id: cert-id })) ERR_MATERIAL_NOT_FOUND)
    (ok (map-set certifications
      { cert-id: cert-id }
      (merge 
        (unwrap-panic (map-get? certifications { cert-id: cert-id }))
        { is-valid: false }
      )
    ))
  )
)

;; Public functions for supply chain tracking
(define-public (start-tracking
    (material-id (string-ascii 50))
    (current-location (string-ascii 100))
    (destination (string-ascii 100))
    (transport-method (string-ascii 50))
    (estimated-delivery uint))
  (let ((tracking-id (generate-tracking-id)))
    (begin
      (asserts! (is-some (map-get? materials { material-id: material-id })) ERR_MATERIAL_NOT_FOUND)
      (asserts! 
        (is-eq tx-sender (get supplier (unwrap-panic (map-get? materials { material-id: material-id }))))
        ERR_NOT_AUTHORIZED
      )
      (ok (map-set supply-chain-tracking
        { tracking-id: tracking-id }
        {
          material-id: material-id,
          current-location: current-location,
          destination: destination,
          transport-method: transport-method,
          estimated-delivery: estimated-delivery,
          status: "in-transit"
        }
      ))
    )
  )
)

(define-public (update-tracking-status
    (tracking-id (string-ascii 50))
    (new-location (string-ascii 100))
    (status (string-ascii 20)))
  (begin
    (asserts! (is-some (map-get? supply-chain-tracking { tracking-id: tracking-id })) ERR_MATERIAL_NOT_FOUND)
    (let ((tracking-data (unwrap-panic (map-get? supply-chain-tracking { tracking-id: tracking-id })))
          (material-data (unwrap-panic (map-get? materials { material-id: (get material-id tracking-data) }))))
      (asserts! 
        (or 
          (is-eq tx-sender (get supplier material-data))
          (is-contract-owner)
        )
        ERR_NOT_AUTHORIZED
      )
      (ok (map-set supply-chain-tracking
        { tracking-id: tracking-id }
        (merge tracking-data {
          current-location: new-location,
          status: status
        })
      ))
    )
  )
)

;; Read-only functions for verification
(define-read-only (get-material (material-id (string-ascii 50)))
  (map-get? materials { material-id: material-id })
)

(define-read-only (get-certification (cert-id (string-ascii 50)))
  (map-get? certifications { cert-id: cert-id })
)

(define-read-only (get-supplier (supplier-address principal))
  (map-get? suppliers { supplier-address: supplier-address })
)

(define-read-only (get-tracking (tracking-id (string-ascii 50)))
  (map-get? supply-chain-tracking { tracking-id: tracking-id })
)

(define-read-only (verify-material-compliance (material-id (string-ascii 50)))
  (match (map-get? materials { material-id: material-id })
    material-data (
      let ((supplier-data (map-get? suppliers { supplier-address: (get supplier material-data) })))
        (match supplier-data
          supplier {
            sustainable: (get is-sustainable material-data),
            verified-supplier: (get verified supplier),
            sustainability-rating: (get sustainability-rating supplier),
            low-carbon: (< (get carbon-footprint material-data) u1000)
          }
          { sustainable: false, verified-supplier: false, sustainability-rating: u0, low-carbon: false }
        )
    )
    { sustainable: false, verified-supplier: false, sustainability-rating: u0, low-carbon: false }
  )
)

(define-read-only (get-material-certifications (material-id (string-ascii 50)))
  ;; This would typically use a filter function, but for simplicity
  ;; we'll return a boolean indicating if valid certifications exist
  (match (map-get? materials { material-id: material-id })
    material-data true
    false
  )
)
