;; Professional Liability Coverage Contract
;; Errors and Omissions Insurance System with Risk Assessment, Claim Management, and Legal Defense

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-unauthorized (err u100))
(define-constant err-already-exists (err u101))
(define-constant err-not-found (err u102))
(define-constant err-invalid-coverage (err u103))
(define-constant err-claim-already-filed (err u104))
(define-constant err-insufficient-funds (err u105))
(define-constant err-invalid-status (err u106))

;; Coverage levels and risk scores
(define-constant basic-coverage-limit u1000000)  ;; $1M
(define-constant premium-coverage-limit u5000000) ;; $5M
(define-constant enterprise-coverage-limit u10000000) ;; $10M

;; Data Variables
(define-data-var next-policy-id uint u1)
(define-data-var next-claim-id uint u1)
(define-data-var total-premiums-collected uint u0)
(define-data-var total-claims-paid uint u0)

;; Data Maps
(define-map policies
  { policy-id: uint }
  {
    policyholder: principal,
    coverage-type: (string-ascii 20),
    coverage-limit: uint,
    premium: uint,
    risk-score: uint,
    active: bool,
    start-date: uint,
    end-date: uint
  }
)

(define-map claims
  { claim-id: uint }
  {
    policy-id: uint,
    claimant: principal,
    amount: uint,
    description: (string-ascii 500),
    status: (string-ascii 20),
    filed-date: uint,
    legal-defense-needed: bool,
    attorney-assigned: (optional principal)
  }
)

(define-map risk-assessments
  { professional: principal }
  {
    industry: (string-ascii 50),
    experience-years: uint,
    past-claims: uint,
    revenue: uint,
    risk-score: uint,
    last-assessment: uint
  }
)

(define-map legal-defense
  { claim-id: uint }
  {
    attorney: principal,
    hourly-rate: uint,
    hours-worked: uint,
    total-cost: uint,
    case-status: (string-ascii 20)
  }
)

;; Public Functions

;; Calculate risk score based on professional profile
(define-public (assess-risk 
    (professional principal)
    (industry (string-ascii 50))
    (experience-years uint)
    (past-claims uint)
    (revenue uint)
  )
  (let (
    (base-score u50)
    (experience-adjustment (if (>= experience-years u10) u0 u20))
    (claims-penalty (* past-claims u15))
    (revenue-adjustment (if (>= revenue u1000000) u10 u0))
    (calculated-score (+ base-score experience-adjustment claims-penalty revenue-adjustment))
  )
    (map-set risk-assessments
      { professional: professional }
      {
        industry: industry,
        experience-years: experience-years,
        past-claims: past-claims,
        revenue: revenue,
        risk-score: calculated-score,
        last-assessment: stacks-block-height
      }
    )
    (ok calculated-score)
  )
)

;; Purchase liability coverage policy
(define-public (purchase-policy 
    (coverage-type (string-ascii 20))
    (coverage-limit uint)
    (duration-blocks uint)
  )
  (let (
    (policy-id (var-get next-policy-id))
    (risk-data (map-get? risk-assessments { professional: tx-sender }))
    (risk-score (default-to u75 (get risk-score risk-data)))
    (base-premium (calculate-premium coverage-limit risk-score duration-blocks))
  )
    (asserts! (is-valid-coverage-type coverage-type) err-invalid-coverage)
    (asserts! (is-valid-coverage-limit coverage-limit) err-invalid-coverage)
    
    (try! (stx-transfer? base-premium tx-sender contract-owner))
    
    (map-set policies
      { policy-id: policy-id }
      {
        policyholder: tx-sender,
        coverage-type: coverage-type,
        coverage-limit: coverage-limit,
        premium: base-premium,
        risk-score: risk-score,
        active: true,
        start-date: stacks-block-height,
        end-date: (+ stacks-block-height duration-blocks)
      }
    )
    
    (var-set next-policy-id (+ policy-id u1))
    (var-set total-premiums-collected (+ (var-get total-premiums-collected) base-premium))
    (ok policy-id)
  )
)

;; File an insurance claim
(define-public (file-claim
    (policy-id uint)
    (amount uint)
    (description (string-ascii 500))
    (legal-defense-needed bool)
  )
  (let (
    (claim-id (var-get next-claim-id))
    (policy-data (unwrap! (map-get? policies { policy-id: policy-id }) err-not-found))
  )
    (asserts! (is-eq (get policyholder policy-data) tx-sender) err-unauthorized)
    (asserts! (get active policy-data) err-invalid-status)
    (asserts! (>= (get end-date policy-data) stacks-block-height) err-invalid-status)
    (asserts! (<= amount (get coverage-limit policy-data)) err-invalid-coverage)
    
    (map-set claims
      { claim-id: claim-id }
      {
        policy-id: policy-id,
        claimant: tx-sender,
        amount: amount,
        description: description,
        status: "pending",
        filed-date: stacks-block-height,
        legal-defense-needed: legal-defense-needed,
        attorney-assigned: none
      }
    )
    
    (var-set next-claim-id (+ claim-id u1))
    (ok claim-id)
  )
)

;; Assign attorney for legal defense
(define-public (assign-attorney
    (claim-id uint)
    (attorney principal)
    (hourly-rate uint)
  )
  (let (
    (claim-data (unwrap! (map-get? claims { claim-id: claim-id }) err-not-found))
  )
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (asserts! (get legal-defense-needed claim-data) err-invalid-status)
    
    (map-set claims
      { claim-id: claim-id }
      (merge claim-data { attorney-assigned: (some attorney) })
    )
    
    (map-set legal-defense
      { claim-id: claim-id }
      {
        attorney: attorney,
        hourly-rate: hourly-rate,
        hours-worked: u0,
        total-cost: u0,
        case-status: "active"
      }
    )
    
    (ok true)
  )
)

;; Process claim payment
(define-public (process-claim
    (claim-id uint)
    (approved bool)
    (payout-amount uint)
  )
  (let (
    (claim-data (unwrap! (map-get? claims { claim-id: claim-id }) err-not-found))
    (policy-data (unwrap! (map-get? policies { policy-id: (get policy-id claim-data) }) err-not-found))
    (new-status (if approved "approved" "denied"))
  )
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (asserts! (is-eq (get status claim-data) "pending") err-invalid-status)
    
    (if approved
      (begin
        (asserts! (<= payout-amount (get coverage-limit policy-data)) err-invalid-coverage)
        (try! (as-contract (stx-transfer? payout-amount tx-sender (get claimant claim-data))))
        (var-set total-claims-paid (+ (var-get total-claims-paid) payout-amount))
      )
      true
    )
    
    (map-set claims
      { claim-id: claim-id }
      (merge claim-data { status: new-status })
    )
    
    (ok approved)
  )
)

;; Read Only Functions

(define-read-only (get-policy (policy-id uint))
  (map-get? policies { policy-id: policy-id })
)

(define-read-only (get-claim (claim-id uint))
  (map-get? claims { claim-id: claim-id })
)

(define-read-only (get-risk-assessment (professional principal))
  (map-get? risk-assessments { professional: professional })
)

(define-read-only (get-legal-defense (claim-id uint))
  (map-get? legal-defense { claim-id: claim-id })
)

(define-read-only (get-contract-stats)
  {
    total-premiums: (var-get total-premiums-collected),
    total-claims-paid: (var-get total-claims-paid),
    next-policy-id: (var-get next-policy-id),
    next-claim-id: (var-get next-claim-id)
  }
)

;; Private Functions

(define-private (calculate-premium (coverage-limit uint) (risk-score uint) (duration-blocks uint))
  (let (
    (base-rate u100) ;; Base rate per block
    (risk-multiplier (+ u100 risk-score)) ;; Risk adjustment
    (coverage-factor (/ coverage-limit u1000000)) ;; Per million coverage
  )
    (* (* (* base-rate duration-blocks) risk-multiplier) coverage-factor)
  )
)

(define-private (is-valid-coverage-type (coverage-type (string-ascii 20)))
  (or 
    (is-eq coverage-type "basic")
    (is-eq coverage-type "premium")
    (is-eq coverage-type "enterprise")
  )
)

(define-private (is-valid-coverage-limit (limit uint))
  (or 
    (is-eq limit basic-coverage-limit)
    (is-eq limit premium-coverage-limit)
    (is-eq limit enterprise-coverage-limit)
  )
)

