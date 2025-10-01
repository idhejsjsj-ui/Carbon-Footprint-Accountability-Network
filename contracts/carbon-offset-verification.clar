;; Carbon Offset Verification Contract
;; Automated verification of carbon offset projects and their impact

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u200))
(define-constant ERR-NOT-FOUND (err u201))
(define-constant ERR-INVALID-AMOUNT (err u202))
(define-constant ERR-ALREADY-EXISTS (err u203))
(define-constant ERR-INVALID-STATUS (err u204))
(define-constant ERR-INSUFFICIENT-CREDITS (err u205))
(define-constant ERR-PROJECT-INACTIVE (err u206))
(define-constant ERR-INVALID-VERIFICATION-PERIOD (err u207))

;; Data Variables
(define-data-var total-projects uint u0)
(define-data-var total-verified-credits uint u0)
(define-data-var total-retired-credits uint u0)
(define-data-var verification-fee uint u100) ;; Fee in microSTX for verification
(define-data-var min-verification-period uint u144) ;; Minimum blocks between verifications (~24 hours)

;; Project Status Types
;; "pending", "active", "suspended", "completed", "cancelled"

;; Credit Status Types
;; "pending", "verified", "issued", "retired", "cancelled"

;; Data Maps
;; Offset project registry
(define-map offset-projects
  uint ;; project-id
  {
    name: (string-ascii 200),
    project-type: (string-ascii 100), ;; forestry, renewable-energy, carbon-capture, etc.
    developer: principal,
    location: (string-ascii 100),
    methodology: (string-ascii 100),
    status: (string-ascii 20),
    registration-block: uint,
    total-estimated-credits: uint,
    total-issued-credits: uint,
    total-retired-credits: uint,
    verification-standard: (string-ascii 50),
    project-documents-hash: (buff 32)
  }
)

;; Credit issuance records
(define-map credit-batches
  uint ;; batch-id
  {
    project-id: uint,
    credit-amount: uint,
    issuance-date: uint,
    vintage-year: uint,
    verification-report-hash: (buff 32),
    verifier: principal,
    status: (string-ascii 20),
    serial-number-start: uint,
    serial-number-end: uint
  }
)

;; Individual credit ownership
(define-map credit-ownership
  { owner: principal, batch-id: uint }
  {
    amount: uint,
    acquisition-date: uint,
    acquisition-price: uint
  }
)

;; Credit retirement records
(define-map credit-retirements
  uint ;; retirement-id
  {
    batch-id: uint,
    retired-by: principal,
    amount: uint,
    retirement-date: uint,
    retirement-reason: (string-ascii 200),
    beneficiary: (optional principal)
  }
)

;; Verification authorities for offset projects
(define-map offset-verifiers
  principal
  {
    name: (string-ascii 100),
    accreditation: (string-ascii 100),
    is-active: bool,
    verified-projects-count: uint,
    total-credits-verified: uint,
    registration-date: uint
  }
)

;; Project monitoring data
(define-map project-monitoring
  { project-id: uint, monitoring-period: uint }
  {
    monitoring-date: uint,
    verified-reductions: uint,
    monitoring-report-hash: (buff 32),
    verifier: principal,
    deviations: (string-ascii 500),
    next-monitoring-due: uint
  }
)

;; Counters
(define-data-var next-project-id uint u1)
(define-data-var next-batch-id uint u1)
(define-data-var next-retirement-id uint u1)

;; Public Functions

;; Register a new offset project
(define-public (register-project 
  (name (string-ascii 200))
  (project-type (string-ascii 100))
  (location (string-ascii 100))
  (methodology (string-ascii 100))
  (estimated-credits uint)
  (verification-standard (string-ascii 50))
  (documents-hash (buff 32))
)
  (let 
    (
      (project-id (var-get next-project-id))
      (developer tx-sender)
    )
    (asserts! (> estimated-credits u0) ERR-INVALID-AMOUNT)
    
    (map-set offset-projects project-id {
      name: name,
      project-type: project-type,
      developer: developer,
      location: location,
      methodology: methodology,
      status: "pending",
      registration-block: burn-block-height,
      total-estimated-credits: estimated-credits,
      total-issued-credits: u0,
      total-retired-credits: u0,
      verification-standard: verification-standard,
      project-documents-hash: documents-hash
    })
    
    (var-set next-project-id (+ project-id u1))
    (var-set total-projects (+ (var-get total-projects) u1))
    
    (ok project-id)
  )
)

;; Verify and activate a project (only by registered verifiers)
(define-public (verify-project (project-id uint) (new-status (string-ascii 20)))
  (let 
    (
      (verifier tx-sender)
      (project-info (unwrap! (map-get? offset-projects project-id) ERR-NOT-FOUND))
      (verifier-info (unwrap! (map-get? offset-verifiers verifier) ERR-UNAUTHORIZED))
    )
    (asserts! (get is-active verifier-info) ERR-UNAUTHORIZED)
    (asserts! (or (is-eq new-status "active") 
                  (is-eq new-status "suspended") 
                  (is-eq new-status "cancelled")) ERR-INVALID-STATUS)
    
    ;; Update project status
    (map-set offset-projects project-id
      (merge project-info { status: new-status })
    )
    
    ;; Update verifier stats if approved
    (if (is-eq new-status "active")
      (map-set offset-verifiers verifier
        (merge verifier-info {
          verified-projects-count: (+ (get verified-projects-count verifier-info) u1)
        })
      )
      true
    )
    
    (ok true)
  )
)

;; Issue carbon credits for verified reductions
(define-public (issue-credits 
  (project-id uint)
  (credit-amount uint)
  (vintage-year uint)
  (verification-report-hash (buff 32))
  (serial-start uint)
)
  (let 
    (
      (batch-id (var-get next-batch-id))
      (verifier tx-sender)
      (project-info (unwrap! (map-get? offset-projects project-id) ERR-NOT-FOUND))
      (verifier-info (unwrap! (map-get? offset-verifiers verifier) ERR-UNAUTHORIZED))
    )
    (asserts! (get is-active verifier-info) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status project-info) "active") ERR-PROJECT-INACTIVE)
    (asserts! (> credit-amount u0) ERR-INVALID-AMOUNT)
    
    ;; Create credit batch
    (map-set credit-batches batch-id {
      project-id: project-id,
      credit-amount: credit-amount,
      issuance-date: burn-block-height,
      vintage-year: vintage-year,
      verification-report-hash: verification-report-hash,
      verifier: verifier,
      status: "issued",
      serial-number-start: serial-start,
      serial-number-end: (+ serial-start credit-amount (- u1))
    })
    
    ;; Assign credits to project developer initially
    (map-set credit-ownership
      { owner: (get developer project-info), batch-id: batch-id }
      {
        amount: credit-amount,
        acquisition-date: burn-block-height,
        acquisition-price: u0
      }
    )
    
    ;; Update project totals
    (map-set offset-projects project-id
      (merge project-info {
        total-issued-credits: (+ (get total-issued-credits project-info) credit-amount)
      })
    )
    
    ;; Update verifier stats
    (map-set offset-verifiers verifier
      (merge verifier-info {
        total-credits-verified: (+ (get total-credits-verified verifier-info) credit-amount)
      })
    )
    
    ;; Update global counters
    (var-set next-batch-id (+ batch-id u1))
    (var-set total-verified-credits (+ (var-get total-verified-credits) credit-amount))
    
    (ok batch-id)
  )
)

;; Transfer credits between owners
(define-public (transfer-credits 
  (batch-id uint)
  (amount uint)
  (recipient principal)
  (transfer-price uint)
)
  (let 
    (
      (sender tx-sender)
      (sender-ownership (unwrap! (map-get? credit-ownership { owner: sender, batch-id: batch-id }) ERR-NOT-FOUND))
      (recipient-ownership (default-to { amount: u0, acquisition-date: u0, acquisition-price: u0 }
        (map-get? credit-ownership { owner: recipient, batch-id: batch-id })))
    )
    (asserts! (>= (get amount sender-ownership) amount) ERR-INSUFFICIENT-CREDITS)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    
    ;; Update sender ownership
    (if (is-eq (get amount sender-ownership) amount)
      (map-delete credit-ownership { owner: sender, batch-id: batch-id })
      (map-set credit-ownership
        { owner: sender, batch-id: batch-id }
        (merge sender-ownership {
          amount: (- (get amount sender-ownership) amount)
        })
      )
    )
    
    ;; Update recipient ownership
    (map-set credit-ownership
      { owner: recipient, batch-id: batch-id }
      {
        amount: (+ (get amount recipient-ownership) amount),
        acquisition-date: burn-block-height,
        acquisition-price: transfer-price
      }
    )
    
    (ok true)
  )
)

;; Retire credits to claim environmental benefit
(define-public (retire-credits 
  (batch-id uint)
  (amount uint)
  (retirement-reason (string-ascii 200))
  (beneficiary (optional principal))
)
  (let 
    (
      (retiree tx-sender)
      (retirement-id (var-get next-retirement-id))
      (ownership (unwrap! (map-get? credit-ownership { owner: retiree, batch-id: batch-id }) ERR-NOT-FOUND))
      (batch-info (unwrap! (map-get? credit-batches batch-id) ERR-NOT-FOUND))
      (project-info (unwrap! (map-get? offset-projects (get project-id batch-info)) ERR-NOT-FOUND))
    )
    (asserts! (>= (get amount ownership) amount) ERR-INSUFFICIENT-CREDITS)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (is-eq (get status batch-info) "issued") ERR-INVALID-STATUS)
    
    ;; Create retirement record
    (map-set credit-retirements retirement-id {
      batch-id: batch-id,
      retired-by: retiree,
      amount: amount,
      retirement-date: burn-block-height,
      retirement-reason: retirement-reason,
      beneficiary: beneficiary
    })
    
    ;; Update ownership
    (if (is-eq (get amount ownership) amount)
      (map-delete credit-ownership { owner: retiree, batch-id: batch-id })
      (map-set credit-ownership
        { owner: retiree, batch-id: batch-id }
        (merge ownership {
          amount: (- (get amount ownership) amount)
        })
      )
    )
    
    ;; Update project retirement totals
    (map-set offset-projects (get project-id batch-info)
      (merge project-info {
        total-retired-credits: (+ (get total-retired-credits project-info) amount)
      })
    )
    
    ;; Update global retirement counter
    (var-set next-retirement-id (+ retirement-id u1))
    (var-set total-retired-credits (+ (var-get total-retired-credits) amount))
    
    (ok retirement-id)
  )
)

;; Add project monitoring data
(define-public (add-monitoring-data 
  (project-id uint)
  (monitoring-period uint)
  (verified-reductions uint)
  (monitoring-report-hash (buff 32))
  (deviations (string-ascii 500))
  (next-monitoring-due uint)
)
  (let 
    (
      (verifier tx-sender)
      (verifier-info (unwrap! (map-get? offset-verifiers verifier) ERR-UNAUTHORIZED))
      (project-info (unwrap! (map-get? offset-projects project-id) ERR-NOT-FOUND))
      (last-monitoring (map-get? project-monitoring { project-id: project-id, monitoring-period: (- monitoring-period u1) }))
    )
    (asserts! (get is-active verifier-info) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status project-info) "active") ERR-PROJECT-INACTIVE)
    
    ;; Ensure minimum time has passed since last verification
    (match last-monitoring
      last-data (asserts! (>= (- burn-block-height (get monitoring-date last-data)) (var-get min-verification-period)) ERR-INVALID-VERIFICATION-PERIOD)
      true
    )
    
    (map-set project-monitoring
      { project-id: project-id, monitoring-period: monitoring-period }
      {
        monitoring-date: burn-block-height,
        verified-reductions: verified-reductions,
        monitoring-report-hash: monitoring-report-hash,
        verifier: verifier,
        deviations: deviations,
        next-monitoring-due: next-monitoring-due
      }
    )
    
    (ok true)
  )
)

;; Register offset verifier (only contract owner)
(define-public (register-verifier 
  (verifier principal)
  (name (string-ascii 100))
  (accreditation (string-ascii 100))
)
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (map-set offset-verifiers verifier {
      name: name,
      accreditation: accreditation,
      is-active: true,
      verified-projects-count: u0,
      total-credits-verified: u0,
      registration-date: burn-block-height
    })
    (ok true)
  )
)

;; Read-only Functions

;; Get project information
(define-read-only (get-project-info (project-id uint))
  (map-get? offset-projects project-id)
)

;; Get credit batch information
(define-read-only (get-credit-batch (batch-id uint))
  (map-get? credit-batches batch-id)
)

;; Get credit ownership
(define-read-only (get-credit-ownership (owner principal) (batch-id uint))
  (map-get? credit-ownership { owner: owner, batch-id: batch-id })
)

;; Get retirement record
(define-read-only (get-retirement-record (retirement-id uint))
  (map-get? credit-retirements retirement-id)
)

;; Get verifier information
(define-read-only (get-verifier-info (verifier principal))
  (map-get? offset-verifiers verifier)
)

;; Get monitoring data
(define-read-only (get-monitoring-data (project-id uint) (monitoring-period uint))
  (map-get? project-monitoring { project-id: project-id, monitoring-period: monitoring-period })
)

;; Get global statistics
(define-read-only (get-global-offset-stats)
  {
    total-projects: (var-get total-projects),
    total-verified-credits: (var-get total-verified-credits),
    total-retired-credits: (var-get total-retired-credits),
    verification-fee: (var-get verification-fee),
    next-project-id: (var-get next-project-id),
    next-batch-id: (var-get next-batch-id)
  }
)

;; Calculate project efficiency
(define-read-only (get-project-efficiency (project-id uint))
  (match (map-get? offset-projects project-id)
    project-info 
      (if (> (get total-estimated-credits project-info) u0)
        (/ (* (get total-issued-credits project-info) u100) (get total-estimated-credits project-info))
        u0
      )
    u0
  )
)

;; Check if credits are available for retirement
(define-read-only (check-retirement-eligibility (owner principal) (batch-id uint) (amount uint))
  (match (map-get? credit-ownership { owner: owner, batch-id: batch-id })
    ownership-info 
      (and 
        (>= (get amount ownership-info) amount)
        (match (map-get? credit-batches batch-id)
          batch-info (is-eq (get status batch-info) "issued")
          false
        )
      )
    false
  )
)

;; title: carbon-offset-verification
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

