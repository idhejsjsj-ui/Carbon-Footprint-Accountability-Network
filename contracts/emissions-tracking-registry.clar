;; Emissions Tracking Registry Contract
;; Real-time carbon emissions monitoring and reporting system

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-INVALID-AMOUNT (err u102))
(define-constant ERR-ALREADY-EXISTS (err u103))
(define-constant ERR-INVALID-VERIFICATION-STATUS (err u104))

;; Data Variables
(define-data-var total-emissions uint u0)
(define-data-var total-registered-entities uint u0)
(define-data-var verification-threshold uint u1000) ;; Minimum verification score

;; Data Maps
;; Entity registration and basic info
(define-map entities
  principal
  {
    name: (string-ascii 100),
    entity-type: (string-ascii 50),
    registration-block: uint,
    is-active: bool,
    verification-score: uint
  }
)

;; Emissions records per entity
(define-map emissions-data
  { entity: principal, record-id: uint }
  {
    co2-equivalent: uint, ;; in grams
    emission-source: (string-ascii 100),
    measurement-method: (string-ascii 50),
    verification-status: (string-ascii 20),
    timestamp: uint,
    data-hash: (buff 32),
    verified-by: (optional principal)
  }
)

;; Counter for emission records per entity
(define-map entity-record-counter principal uint)

;; Emissions summary per entity
(define-map entity-emissions-summary
  principal
  {
    total-emissions: uint,
    last-updated: uint,
    record-count: uint,
    verified-emissions: uint
  }
)

;; Verification authorities
(define-map verification-authorities
  principal
  {
    name: (string-ascii 100),
    is-active: bool,
    verification-count: uint,
    registration-block: uint
  }
)

;; Monthly emissions tracking
(define-map monthly-emissions
  { entity: principal, year: uint, month: uint }
  {
    total-co2: uint,
    record-count: uint,
    verified-percentage: uint
  }
)

;; Public Functions

;; Register a new entity in the emissions tracking system
(define-public (register-entity (name (string-ascii 100)) (entity-type (string-ascii 50)))
  (let ((entity tx-sender))
    (asserts! (is-none (map-get? entities entity)) ERR-ALREADY-EXISTS)
    (map-set entities entity {
      name: name,
      entity-type: entity-type,
      registration-block: burn-block-height,
      is-active: true,
      verification-score: u0
    })
    (map-set entity-record-counter entity u0)
    (map-set entity-emissions-summary entity {
      total-emissions: u0,
      last-updated: burn-block-height,
      record-count: u0,
      verified-emissions: u0
    })
    (var-set total-registered-entities (+ (var-get total-registered-entities) u1))
    (ok true)
  )
)

;; Add emission data for an entity
(define-public (add-emission-record 
  (co2-equivalent uint)
  (emission-source (string-ascii 100))
  (measurement-method (string-ascii 50))
  (data-hash (buff 32))
)
  (let 
    (
      (entity tx-sender)
      (current-counter (default-to u0 (map-get? entity-record-counter entity)))
      (new-record-id (+ current-counter u1))
      (current-summary (unwrap! (map-get? entity-emissions-summary entity) ERR-NOT-FOUND))
    )
    ;; Ensure entity is registered
    (asserts! (is-some (map-get? entities entity)) ERR-NOT-FOUND)
    (asserts! (> co2-equivalent u0) ERR-INVALID-AMOUNT)
    
    ;; Add emission record
    (map-set emissions-data
      { entity: entity, record-id: new-record-id }
      {
        co2-equivalent: co2-equivalent,
        emission-source: emission-source,
        measurement-method: measurement-method,
        verification-status: "pending",
        timestamp: burn-block-height,
        data-hash: data-hash,
        verified-by: none
      }
    )
    
    ;; Update counters and summary
    (map-set entity-record-counter entity new-record-id)
    (map-set entity-emissions-summary entity {
      total-emissions: (+ (get total-emissions current-summary) co2-equivalent),
      last-updated: burn-block-height,
      record-count: (+ (get record-count current-summary) u1),
      verified-emissions: (get verified-emissions current-summary)
    })
    
    ;; Update global total
    (var-set total-emissions (+ (var-get total-emissions) co2-equivalent))
    
    ;; Update monthly tracking
    (update-monthly-emissions entity co2-equivalent)
    
    (ok new-record-id)
  )
)

;; Verify an emission record (only by verification authorities)
(define-public (verify-emission-record (entity principal) (record-id uint) (verification-status (string-ascii 20)))
  (let 
    (
      (verifier tx-sender)
      (record-key { entity: entity, record-id: record-id })
      (existing-record (unwrap! (map-get? emissions-data record-key) ERR-NOT-FOUND))
      (authority-info (unwrap! (map-get? verification-authorities verifier) ERR-UNAUTHORIZED))
    )
    ;; Ensure verifier is active authority
    (asserts! (get is-active authority-info) ERR-UNAUTHORIZED)
    (asserts! (or (is-eq verification-status "verified") (is-eq verification-status "rejected")) ERR-INVALID-VERIFICATION-STATUS)
    
    ;; Update record with verification
    (map-set emissions-data record-key
      (merge existing-record {
        verification-status: verification-status,
        verified-by: (some verifier)
      })
    )
    
    ;; Update authority verification count
    (map-set verification-authorities verifier
      (merge authority-info {
        verification-count: (+ (get verification-count authority-info) u1)
      })
    )
    
    ;; Update entity verification score and verified emissions if verified
    (if (is-eq verification-status "verified")
      (begin
        (update-entity-verification-score entity true)
        (update-verified-emissions entity (get co2-equivalent existing-record))
      )
      (update-entity-verification-score entity false)
    )
    
    (ok true)
  )
)

;; Register verification authority (only contract owner)
(define-public (register-verification-authority (authority principal) (name (string-ascii 100)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (map-set verification-authorities authority {
      name: name,
      is-active: true,
      verification-count: u0,
      registration-block: burn-block-height
    })
    (ok true)
  )
)

;; Deactivate entity (only contract owner or entity itself)
(define-public (deactivate-entity (entity principal))
  (let ((entity-info (unwrap! (map-get? entities entity) ERR-NOT-FOUND)))
    (asserts! (or (is-eq tx-sender CONTRACT-OWNER) (is-eq tx-sender entity)) ERR-UNAUTHORIZED)
    (map-set entities entity (merge entity-info { is-active: false }))
    (ok true)
  )
)

;; Read-only Functions

;; Get entity information
(define-read-only (get-entity-info (entity principal))
  (map-get? entities entity)
)

;; Get emission record
(define-read-only (get-emission-record (entity principal) (record-id uint))
  (map-get? emissions-data { entity: entity, record-id: record-id })
)

;; Get entity emissions summary
(define-read-only (get-entity-summary (entity principal))
  (map-get? entity-emissions-summary entity)
)

;; Get global statistics
(define-read-only (get-global-stats)
  {
    total-emissions: (var-get total-emissions),
    total-entities: (var-get total-registered-entities),
    verification-threshold: (var-get verification-threshold)
  }
)

;; Get monthly emissions for entity
(define-read-only (get-monthly-emissions (entity principal) (year uint) (month uint))
  (map-get? monthly-emissions { entity: entity, year: year, month: month })
)

;; Get verification authority info
(define-read-only (get-verification-authority (authority principal))
  (map-get? verification-authorities authority)
)

;; Check if entity meets verification threshold
(define-read-only (meets-verification-threshold (entity principal))
  (match (map-get? entities entity)
    entity-info (>= (get verification-score entity-info) (var-get verification-threshold))
    false
  )
)

;; Private Functions

;; Update entity verification score
(define-private (update-entity-verification-score (entity principal) (is-positive bool))
  (let ((entity-info (unwrap-panic (map-get? entities entity))))
    (map-set entities entity
      (merge entity-info {
        verification-score: (if is-positive 
          (+ (get verification-score entity-info) u100)
          (if (>= (get verification-score entity-info) u50)
            (- (get verification-score entity-info) u50)
            u0
          )
        )
      })
    )
  )
)

;; Update verified emissions in summary
(define-private (update-verified-emissions (entity principal) (verified-amount uint))
  (let ((current-summary (unwrap-panic (map-get? entity-emissions-summary entity))))
    (map-set entity-emissions-summary entity
      (merge current-summary {
        verified-emissions: (+ (get verified-emissions current-summary) verified-amount)
      })
    )
  )
)

;; Update monthly emissions tracking
(define-private (update-monthly-emissions (entity principal) (co2-amount uint))
  (let 
    (
      (current-year u2025) ;; Simplified - in real implementation would calculate from block-height
      (current-month u10)  ;; Simplified - in real implementation would calculate from block-height
      (monthly-key { entity: entity, year: current-year, month: current-month })
      (current-monthly (default-to { total-co2: u0, record-count: u0, verified-percentage: u0 } 
        (map-get? monthly-emissions monthly-key)))
    )
    (map-set monthly-emissions monthly-key {
      total-co2: (+ (get total-co2 current-monthly) co2-amount),
      record-count: (+ (get record-count current-monthly) u1),
      verified-percentage: (get verified-percentage current-monthly) ;; Updated separately during verification
    })
  )
)


