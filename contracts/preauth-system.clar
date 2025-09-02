
;; title: Health Insurance Pre-Authorization System
;; version: 1.0.0
;; summary: Automated approval system for medical procedures with criteria checking
;; description: Smart contract for managing health insurance pre-authorizations with provider network verification and real-time decision processing

;; traits

;; token definitions

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_INVALID_REQUEST (err u101))
(define-constant ERR_REQUEST_EXISTS (err u102))
(define-constant ERR_REQUEST_NOT_FOUND (err u103))
(define-constant ERR_INVALID_PROVIDER (err u104))
(define-constant ERR_PROCEDURE_NOT_COVERED (err u105))
(define-constant ERR_INSUFFICIENT_COVERAGE (err u106))

(define-constant APPROVAL_STATUS_PENDING u0)
(define-constant APPROVAL_STATUS_APPROVED u1)
(define-constant APPROVAL_STATUS_DENIED u2)

(define-constant PROCEDURE_ROUTINE u0)
(define-constant PROCEDURE_SPECIALIST u1)
(define-constant PROCEDURE_EMERGENCY u2)

;; data vars
(define-data-var next-request-id uint u1)
(define-data-var total-approved-amount uint u0)
(define-data-var total-requests uint u0)

;; data maps
;; Provider network registry
(define-map providers
    principal
    {
        name: (string-ascii 100),
        specialty: (string-ascii 50),
        network-tier: uint,
        active: bool
    }
)

;; Covered procedures with coverage limits
(define-map covered-procedures
    (string-ascii 50)
    {
        procedure-type: uint,
        max-coverage: uint,
        requires-preauth: bool,
        network-only: bool
    }
)

;; Patient policies
(define-map patient-policies
    principal
    {
        policy-number: (string-ascii 20),
        coverage-limit: uint,
        deductible: uint,
        active: bool
    }
)

;; Pre-authorization requests
(define-map preauth-requests
    uint
    {
        patient: principal,
        provider: principal,
        procedure-code: (string-ascii 50),
        estimated-cost: uint,
        status: uint,
        approved-amount: uint,
        request-timestamp: uint,
        decision-timestamp: (optional uint),
        notes: (string-ascii 200)
    }
)

;; Patient request history
(define-map patient-requests
    principal
    (list 100 uint)
)

;; public functions

;; Register a healthcare provider
(define-public (register-provider (provider principal) (name (string-ascii 100)) (specialty (string-ascii 50)) (network-tier uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
        (asserts! (and (>= network-tier u1) (<= network-tier u3)) ERR_INVALID_REQUEST)
        (map-set providers provider {
            name: name,
            specialty: specialty,
            network-tier: network-tier,
            active: true
        })
        (ok true)
    )
)

;; Register a covered procedure
(define-public (register-procedure (procedure-code (string-ascii 50)) (procedure-type uint) (max-coverage uint) (requires-preauth bool) (network-only bool))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
        (asserts! (and (>= procedure-type u0) (<= procedure-type u2)) ERR_INVALID_REQUEST)
        (map-set covered-procedures procedure-code {
            procedure-type: procedure-type,
            max-coverage: max-coverage,
            requires-preauth: requires-preauth,
            network-only: network-only
        })
        (ok true)
    )
)

;; Register a patient policy
(define-public (register-patient (patient principal) (policy-number (string-ascii 20)) (coverage-limit uint) (deductible uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
        (map-set patient-policies patient {
            policy-number: policy-number,
            coverage-limit: coverage-limit,
            deductible: deductible,
            active: true
        })
        (ok true)
    )
)

;; Submit pre-authorization request
(define-public (submit-preauth-request (provider principal) (procedure-code (string-ascii 50)) (estimated-cost uint) (notes (string-ascii 200)))
    (let (
        (request-id (var-get next-request-id))
        (patient tx-sender)
        (current-requests (default-to (list) (map-get? patient-requests patient)))
    )
        ;; Validate patient has active policy
        (asserts! (is-some (get active (map-get? patient-policies patient))) ERR_INVALID_REQUEST)
        (asserts! (get active (default-to {policy-number: "", coverage-limit: u0, deductible: u0, active: false} (map-get? patient-policies patient))) ERR_INVALID_REQUEST)
        
        ;; Validate provider is in network
        (asserts! (is-some (get active (map-get? providers provider))) ERR_INVALID_PROVIDER)
        (asserts! (get active (default-to {name: "", specialty: "", network-tier: u0, active: false} (map-get? providers provider))) ERR_INVALID_PROVIDER)
        
        ;; Validate procedure is covered
        (asserts! (is-some (map-get? covered-procedures procedure-code)) ERR_PROCEDURE_NOT_COVERED)
        
        ;; Create request
        (map-set preauth-requests request-id {
            patient: patient,
            provider: provider,
            procedure-code: procedure-code,
            estimated-cost: estimated-cost,
            status: APPROVAL_STATUS_PENDING,
            approved-amount: u0,
            request-timestamp: stacks-block-height,
            decision-timestamp: none,
            notes: notes
        })
        
        ;; Update patient request history
        (map-set patient-requests patient (unwrap-panic (as-max-len? (append current-requests request-id) u100)))
        
        ;; Update counters
        (var-set next-request-id (+ request-id u1))
        (var-set total-requests (+ (var-get total-requests) u1))
        
        (ok request-id)
    )
)

;; Process pre-authorization request (admin only)
(define-public (process-request (request-id uint) (approved bool) (approved-amount uint))
    (let (
        (request (unwrap! (map-get? preauth-requests request-id) ERR_REQUEST_NOT_FOUND))
        (procedure-info (unwrap! (map-get? covered-procedures (get procedure-code request)) ERR_PROCEDURE_NOT_COVERED))
        (patient-policy (unwrap! (map-get? patient-policies (get patient request)) ERR_INVALID_REQUEST))
        (new-status (if approved APPROVAL_STATUS_APPROVED APPROVAL_STATUS_DENIED))
        (final-approved-amount (if approved approved-amount u0))
    )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
        (asserts! (is-eq (get status request) APPROVAL_STATUS_PENDING) ERR_INVALID_REQUEST)
        
        ;; Validate approved amount doesn't exceed procedure coverage
        (asserts! (or (not approved) (<= approved-amount (get max-coverage procedure-info))) ERR_INSUFFICIENT_COVERAGE)
        
        ;; Update request
        (map-set preauth-requests request-id (merge request {
            status: new-status,
            approved-amount: final-approved-amount,
            decision-timestamp: (some stacks-block-height)
        }))
        
        ;; Update total approved amount if approved
        (if approved
            (var-set total-approved-amount (+ (var-get total-approved-amount) final-approved-amount))
            true
        )
        
        (ok true)
    )
)

;; Emergency auto-approval for urgent cases
(define-public (emergency-approval (provider principal) (procedure-code (string-ascii 50)) (estimated-cost uint))
    (let (
        (request-id (var-get next-request-id))
        (patient tx-sender)
        (procedure-info (unwrap! (map-get? covered-procedures procedure-code) ERR_PROCEDURE_NOT_COVERED))
        (current-requests (default-to (list) (map-get? patient-requests patient)))
    )
        ;; Validate emergency procedure type
        (asserts! (is-eq (get procedure-type procedure-info) PROCEDURE_EMERGENCY) ERR_INVALID_REQUEST)
        
        ;; Validate patient has active policy
        (asserts! (is-some (get active (map-get? patient-policies patient))) ERR_INVALID_REQUEST)
        (asserts! (get active (default-to {policy-number: "", coverage-limit: u0, deductible: u0, active: false} (map-get? patient-policies patient))) ERR_INVALID_REQUEST)
        
        ;; Validate provider is in network
        (asserts! (is-some (get active (map-get? providers provider))) ERR_INVALID_PROVIDER)
        (asserts! (get active (default-to {name: "", specialty: "", network-tier: u0, active: false} (map-get? providers provider))) ERR_INVALID_PROVIDER)
        
        ;; Auto-approve up to procedure max coverage
        (let ((approved-amount (if (<= estimated-cost (get max-coverage procedure-info)) estimated-cost (get max-coverage procedure-info))))
            ;; Create approved request
            (map-set preauth-requests request-id {
                patient: patient,
                provider: provider,
                procedure-code: procedure-code,
                estimated-cost: estimated-cost,
                status: APPROVAL_STATUS_APPROVED,
                approved-amount: approved-amount,
                request-timestamp: stacks-block-height,
                decision-timestamp: (some stacks-block-height),
                notes: "EMERGENCY AUTO-APPROVAL"
            })
            
            ;; Update patient request history
            (map-set patient-requests patient (unwrap-panic (as-max-len? (append current-requests request-id) u100)))
            
            ;; Update counters
            (var-set next-request-id (+ request-id u1))
            (var-set total-requests (+ (var-get total-requests) u1))
            (var-set total-approved-amount (+ (var-get total-approved-amount) approved-amount))
            
            (ok request-id)
        )
    )
)

;; read only functions

;; Get request details
(define-read-only (get-request (request-id uint))
    (map-get? preauth-requests request-id)
)

;; Get provider details
(define-read-only (get-provider (provider principal))
    (map-get? providers provider)
)

;; Get procedure coverage info
(define-read-only (get-procedure-coverage (procedure-code (string-ascii 50)))
    (map-get? covered-procedures procedure-code)
)

;; Get patient policy info
(define-read-only (get-patient-policy (patient principal))
    (map-get? patient-policies patient)
)

;; Get patient request history
(define-read-only (get-patient-requests (patient principal))
    (map-get? patient-requests patient)
)

;; Check if procedure requires pre-authorization
(define-read-only (check-preauth-required (procedure-code (string-ascii 50)))
    (match (map-get? covered-procedures procedure-code)
        procedure-info (ok (get requires-preauth procedure-info))
        ERR_PROCEDURE_NOT_COVERED
    )
)

;; Validate request eligibility
(define-read-only (validate-request (patient principal) (provider principal) (procedure-code (string-ascii 50)) (estimated-cost uint))
    (let (
        (patient-policy (map-get? patient-policies patient))
        (provider-info (map-get? providers provider))
        (procedure-info (map-get? covered-procedures procedure-code))
    )
        (and
            ;; Patient has active policy
            (is-some patient-policy)
            (get active (unwrap-panic patient-policy))
            ;; Provider is active in network
            (is-some provider-info)
            (get active (unwrap-panic provider-info))
            ;; Procedure is covered
            (is-some procedure-info)
            ;; Cost doesn't exceed maximum coverage
            (<= estimated-cost (get max-coverage (unwrap-panic procedure-info)))
        )
    )
)

;; Get system statistics
(define-read-only (get-system-stats)
    {
        total-requests: (var-get total-requests),
        total-approved-amount: (var-get total-approved-amount),
        next-request-id: (var-get next-request-id)
    }
)

;; private functions

;; Helper function to check network requirements
(define-private (check-network-requirements (provider principal) (procedure-code (string-ascii 50)))
    (let (
        (provider-info (unwrap! (map-get? providers provider) false))
        (procedure-info (unwrap! (map-get? covered-procedures procedure-code) false))
    )
        (if (get network-only procedure-info)
            (and (get active provider-info) (<= (get network-tier provider-info) u2))
            (get active provider-info)
        )
    )
)
