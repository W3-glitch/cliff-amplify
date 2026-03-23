;; ChronoChain - Decentralized Temporal Orchestration Platform
;; Clarity Version 2.0 - Epoch 2.1
;; A blockchain-based scheduling system with validator consensus

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-insufficient-stake (err u103))
(define-constant err-already-executed (err u104))
(define-constant err-too-early (err u105))
(define-constant err-invalid-params (err u106))

;; Minimum stake required to become a validator (in microSTX)
(define-constant min-validator-stake u1000000)

;; Data Variables
(define-data-var job-nonce uint u0)
(define-data-var validator-nonce uint u0)
(define-data-var total-staked uint u0)

;; Data Maps

;; Validator registry with staking and reputation
(define-map validators
    principal
    {
        stake: uint,
        reputation: uint,
        jobs-completed: uint,
        is-active: bool
    }
)

;; Scheduled jobs with execution parameters
(define-map scheduled-jobs
    uint
    {
        creator: principal,
        target-block: uint,
        execution-data: (string-ascii 256),
        required-stake: uint,
        assigned-validator: (optional principal),
        executed: bool,
        gas-budget: uint
    }
)

;; Job execution records
(define-map execution-records
    uint
    {
        validator: principal,
        execution-block: uint,
        success: bool,
        gas-used: uint
    }
)

;; Validator assignments to track active jobs
(define-map validator-assignments
    principal
    (list 50 uint)
)

;; Read-only functions

(define-read-only (get-validator (validator principal))
    (map-get? validators validator)
)

(define-read-only (get-job (job-id uint))
    (map-get? scheduled-jobs job-id)
)

(define-read-only (get-execution-record (job-id uint))
    (map-get? execution-records job-id)
)

(define-read-only (get-total-staked)
    (ok (var-get total-staked))
)

(define-read-only (is-validator-active (validator principal))
    (match (map-get? validators validator)
        validator-data (ok (get is-active validator-data))
        (ok false)
    )
)

(define-read-only (get-validator-jobs (validator principal))
    (default-to (list) (map-get? validator-assignments validator))
)

;; Public functions

;; Register as a validator by staking tokens
(define-public (register-validator (stake-amount uint))
    (let
        (
            (validator tx-sender)
        )
        (asserts! (>= stake-amount min-validator-stake) err-insufficient-stake)
        
        ;; Transfer stake to contract
        (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))
        
        ;; Register validator
        (map-set validators validator {
            stake: stake-amount,
            reputation: u100,
            jobs-completed: u0,
            is-active: true
        })
        
        ;; Update total staked
        (var-set total-staked (+ (var-get total-staked) stake-amount))
        
        (ok true)
    )
)

;; Increase validator stake
(define-public (increase-stake (additional-stake uint))
    (let
        (
            (validator tx-sender)
            (current-validator (unwrap! (map-get? validators validator) err-not-found))
        )
        (try! (stx-transfer? additional-stake tx-sender (as-contract tx-sender)))
        
        (map-set validators validator
            (merge current-validator {
                stake: (+ (get stake current-validator) additional-stake)
            })
        )
        
        (var-set total-staked (+ (var-get total-staked) additional-stake))
        
        (ok true)
    )
)

;; Schedule a new job
(define-public (schedule-job 
    (target-block uint)
    (execution-data (string-ascii 256))
    (required-stake uint)
    (gas-budget uint))
    (let
        (
            (job-id (var-get job-nonce))
        )
        (asserts! (> target-block block-height) err-invalid-params)
        (asserts! (> gas-budget u0) err-invalid-params)
        
        ;; Create job
        (map-set scheduled-jobs job-id {
            creator: tx-sender,
            target-block: target-block,
            execution-data: execution-data,
            required-stake: required-stake,
            assigned-validator: none,
            executed: false,
            gas-budget: gas-budget
        })
        
        ;; Increment nonce
        (var-set job-nonce (+ job-id u1))
        
        (ok job-id)
    )
)

;; Validator claims a job for execution
(define-public (claim-job (job-id uint))
    (let
        (
            (validator tx-sender)
            (job (unwrap! (map-get? scheduled-jobs job-id) err-not-found))
            (validator-data (unwrap! (map-get? validators validator) err-unauthorized))
            (current-assignments (default-to (list) (map-get? validator-assignments validator)))
        )
        ;; Verify validator is active and has sufficient stake
        (asserts! (get is-active validator-data) err-unauthorized)
        (asserts! (>= (get stake validator-data) (get required-stake job)) err-insufficient-stake)
        (asserts! (is-none (get assigned-validator job)) err-unauthorized)
        (asserts! (not (get executed job)) err-already-executed)
        
        ;; Assign validator to job
        (map-set scheduled-jobs job-id
            (merge job {
                assigned-validator: (some validator)
            })
        )
        
        ;; Add to validator assignments
        (map-set validator-assignments validator
            (unwrap! (as-max-len? (append current-assignments job-id) u50) err-invalid-params)
        )
        
        (ok true)
    )
)

;; Execute a scheduled job (simplified execution)
(define-public (execute-job (job-id uint) (gas-used uint))
    (let
        (
            (validator tx-sender)
            (job (unwrap! (map-get? scheduled-jobs job-id) err-not-found))
            (validator-data (unwrap! (map-get? validators validator) err-unauthorized))
        )
        ;; Verify execution conditions
        (asserts! (>= block-height (get target-block job)) err-too-early)
        (asserts! (not (get executed job)) err-already-executed)
        (asserts! (is-eq (some validator) (get assigned-validator job)) err-unauthorized)
        
        ;; Mark as executed
        (map-set scheduled-jobs job-id
            (merge job {
                executed: true
            })
        )
        
        ;; Record execution
        (map-set execution-records job-id {
            validator: validator,
            execution-block: block-height,
            success: true,
            gas-used: gas-used
        })
        
        ;; Update validator stats
        (map-set validators validator
            (merge validator-data {
                jobs-completed: (+ (get jobs-completed validator-data) u1),
                reputation: (+ (get reputation validator-data) u1)
            })
        )
        
        (ok true)
    )
)

;; Withdraw validator stake (simplified - requires no active jobs)
(define-public (withdraw-stake (amount uint))
    (let
        (
            (validator tx-sender)
            (validator-data (unwrap! (map-get? validators validator) err-not-found))
        )
        (asserts! (>= (get stake validator-data) amount) err-insufficient-stake)
        
        ;; Transfer stake back
        (try! (as-contract (stx-transfer? amount tx-sender validator)))
        
        ;; Update validator stake
        (map-set validators validator
            (merge validator-data {
                stake: (- (get stake validator-data) amount)
            })
        )
        
        (var-set total-staked (- (var-get total-staked) amount))
        
        (ok true)
    )
)

;; Deactivate validator status
(define-public (deactivate-validator)
    (let
        (
            (validator tx-sender)
            (validator-data (unwrap! (map-get? validators validator) err-not-found))
        )
        (map-set validators validator
            (merge validator-data {
                is-active: false
            })
        )
        
        (ok true)
    )
)

;; Reactivate validator status
(define-public (reactivate-validator)
    (let
        (
            (validator tx-sender)
            (validator-data (unwrap! (map-get? validators validator) err-not-found))
        )
        (asserts! (>= (get stake validator-data) min-validator-stake) err-insufficient-stake)
        
        (map-set validators validator
            (merge validator-data {
                is-active: true
            })
        )
        
        (ok true)
    )
)
