;; Medical Billing Transparency Smart Contract
;; Provides healthcare cost disclosure, insurance coverage estimation, and payment plan management

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u101))
(define-constant ERR_PROCEDURE_NOT_FOUND (err u102))
(define-constant ERR_INVALID_COVERAGE (err u103))
(define-constant ERR_PAYMENT_PLAN_EXISTS (err u104))
(define-constant ERR_PAYMENT_PLAN_NOT_FOUND (err u105))
(define-constant ERR_INVALID_AMOUNT (err u106))

;; Data structures
(define-map medical-procedures 
  { procedure-id: uint }
  { 
    procedure-name: (string-ascii 100),
    base-cost: uint,
    provider: principal,
    description: (string-ascii 200),
    created-at: uint
  }
)

(define-map insurance-coverage
  { patient: principal, procedure-id: uint }
  {
    coverage-percentage: uint,
    deductible: uint,
    copay: uint,
    out-of-pocket-max: uint,
    estimated-patient-cost: uint
  }
)

(define-map payment-plans
  { patient: principal, procedure-id: uint }
  {
    total-amount: uint,
    monthly-payment: uint,
    remaining-balance: uint,
    installments: uint,
    created-at: uint,
    status: (string-ascii 20)
  }
)

;; Data variables
(define-data-var next-procedure-id uint u1)

;; Private functions
(define-private (calculate-patient-cost (base-cost uint) (coverage-percentage uint) (deductible uint) (copay uint))
  (let (
    (insurance-covered (/ (* base-cost coverage-percentage) u100))
    (patient-responsibility (- base-cost insurance-covered))
  )
    (+ patient-responsibility deductible copay)
  )
)

;; Public functions

;; Add a new medical procedure (only contract owner)
(define-public (add-procedure (procedure-name (string-ascii 100)) (base-cost uint) (description (string-ascii 200)))
  (let (
    (procedure-id (var-get next-procedure-id))
  )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (> base-cost u0) ERR_INVALID_AMOUNT)
    
    (map-set medical-procedures
      { procedure-id: procedure-id }
      {
        procedure-name: procedure-name,
        base-cost: base-cost,
        provider: tx-sender,
        description: description,
        created-at: stacks-block-height
      }
    )
    
    (var-set next-procedure-id (+ procedure-id u1))
    (ok procedure-id)
  )
)

;; Get procedure details
(define-read-only (get-procedure (procedure-id uint))
  (map-get? medical-procedures { procedure-id: procedure-id })
)

;; Set insurance coverage for a patient's procedure
(define-public (set-insurance-coverage 
  (patient principal) 
  (procedure-id uint) 
  (coverage-percentage uint) 
  (deductible uint) 
  (copay uint) 
  (out-of-pocket-max uint))
  (let (
    (procedure-data (unwrap! (get-procedure procedure-id) ERR_PROCEDURE_NOT_FOUND))
    (base-cost (get base-cost procedure-data))
    (estimated-cost (calculate-patient-cost base-cost coverage-percentage deductible copay))
  )
    (asserts! (<= coverage-percentage u100) ERR_INVALID_COVERAGE)
    
    (map-set insurance-coverage
      { patient: patient, procedure-id: procedure-id }
      {
        coverage-percentage: coverage-percentage,
        deductible: deductible,
        copay: copay,
        out-of-pocket-max: out-of-pocket-max,
        estimated-patient-cost: estimated-cost
      }
    )
    (ok estimated-cost)
  )
)

;; Get insurance coverage details
(define-read-only (get-insurance-coverage (patient principal) (procedure-id uint))
  (map-get? insurance-coverage { patient: patient, procedure-id: procedure-id })
)

;; Create a payment plan for a patient
(define-public (create-payment-plan 
  (patient principal) 
  (procedure-id uint) 
  (installments uint))
  (let (
    (coverage-data (unwrap! (get-insurance-coverage patient procedure-id) ERR_INVALID_COVERAGE))
    (total-amount (get estimated-patient-cost coverage-data))
    (monthly-payment (/ total-amount installments))
  )
    (asserts! (is-none (get-payment-plan patient procedure-id)) ERR_PAYMENT_PLAN_EXISTS)
    (asserts! (> installments u0) ERR_INVALID_AMOUNT)
    
    (map-set payment-plans
      { patient: patient, procedure-id: procedure-id }
      {
        total-amount: total-amount,
        monthly-payment: monthly-payment,
        remaining-balance: total-amount,
        installments: installments,
        created-at: stacks-block-height,
        status: "active"
      }
    )
    (ok monthly-payment)
  )
)

;; Get payment plan details
(define-read-only (get-payment-plan (patient principal) (procedure-id uint))
  (map-get? payment-plans { patient: patient, procedure-id: procedure-id })
)

;; Make a payment towards a payment plan
(define-public (make-payment (patient principal) (procedure-id uint) (payment-amount uint))
  (let (
    (plan-data (unwrap! (get-payment-plan patient procedure-id) ERR_PAYMENT_PLAN_NOT_FOUND))
    (current-balance (get remaining-balance plan-data))
    (new-balance (if (>= payment-amount current-balance) u0 (- current-balance payment-amount)))
    (new-status (if (is-eq new-balance u0) "completed" "active"))
  )
    (asserts! (> payment-amount u0) ERR_INVALID_AMOUNT)
    (asserts! (<= payment-amount current-balance) ERR_INVALID_AMOUNT)
    
    (map-set payment-plans
      { patient: patient, procedure-id: procedure-id }
      (merge plan-data {
        remaining-balance: new-balance,
        status: new-status
      })
    )
    (ok new-balance)
  )
)

;; Get cost estimate for a procedure with patient's insurance
(define-read-only (get-cost-estimate (patient principal) (procedure-id uint))
  (match (get-insurance-coverage patient procedure-id)
    coverage-data (ok (get estimated-patient-cost coverage-data))
    (match (get-procedure procedure-id)
      procedure-data (ok (get base-cost procedure-data))
      ERR_PROCEDURE_NOT_FOUND
    )
  )
)
