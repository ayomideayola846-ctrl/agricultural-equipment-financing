;; Agricultural Equipment Financing Smart Contract
;; Lending platform with credit assessment, loan processing, and collateral management

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-loan-not-active (err u104))
(define-constant err-insufficient-collateral (err u105))

;; Data variables
(define-data-var next-application-id uint u1)
(define-data-var next-loan-id uint u1)
(define-data-var next-collateral-id uint u1)

;; Loan applications
(define-map loan-applications
  { application-id: uint }
  {
    borrower: principal,
    requested-amount: uint,
    equipment-type: (string-ascii 100),
    equipment-value: uint,
    application-date: uint,
    status: (string-ascii 20),
    credit-score: (optional uint),
    reviewer: (optional principal)
  }
)

;; Credit assessments
(define-map credit-assessments
  { borrower: principal }
  {
    credit-score: uint,
    debt-to-income: uint,
    assessment-date: uint,
    assessor: principal,
    notes: (string-ascii 300)
  }
)

;; Active loans
(define-map loans
  { loan-id: uint }
  {
    borrower: principal,
    principal-amount: uint,
    interest-rate: uint,
    term-months: uint,
    monthly-payment: uint,
    start-date: uint,
    status: (string-ascii 20),
    collateral-id: uint
  }
)

;; Collateral registry
(define-map collateral
  { collateral-id: uint }
  {
    owner: principal,
    equipment-type: (string-ascii 100),
    model: (string-ascii 100),
    serial-number: (string-ascii 50),
    appraised-value: uint,
    appraisal-date: uint,
    status: (string-ascii 20)
  }
)

;; Payment tracking
(define-map payments
  { loan-id: uint, payment-number: uint }
  {
    amount: uint,
    payment-date: uint,
    principal-portion: uint,
    interest-portion: uint,
    status: (string-ascii 20)
  }
)

;; Loan balances
(define-map loan-balances
  { loan-id: uint }
  {
    remaining-principal: uint,
    total-interest-paid: uint,
    last-payment-date: uint,
    next-due-date: uint,
    payments-made: uint
  }
)

;; Read-only functions
(define-read-only (get-application (application-id uint))
  (map-get? loan-applications { application-id: application-id })
)

(define-read-only (get-credit-assessment (borrower principal))
  (map-get? credit-assessments { borrower: borrower })
)

(define-read-only (get-loan (loan-id uint))
  (map-get? loans { loan-id: loan-id })
)

(define-read-only (get-collateral (collateral-id uint))
  (map-get? collateral { collateral-id: collateral-id })
)

(define-read-only (get-loan-balance (loan-id uint))
  (map-get? loan-balances { loan-id: loan-id })
)

(define-read-only (get-payment (loan-id uint) (payment-number uint))
  (map-get? payments { loan-id: loan-id, payment-number: payment-number })
)

;; Public functions
(define-public (submit-loan-application
    (requested-amount uint)
    (equipment-type (string-ascii 100))
    (equipment-value uint))
  (let
    (
      (application-id (var-get next-application-id))
      (application-date burn-block-height)
    )
    (asserts! (> requested-amount u0) err-invalid-amount)
    (asserts! (> equipment-value u0) err-invalid-amount)
    (map-set loan-applications
      { application-id: application-id }
      {
        borrower: tx-sender,
        requested-amount: requested-amount,
        equipment-type: equipment-type,
        equipment-value: equipment-value,
        application-date: application-date,
        status: "pending",
        credit-score: none,
        reviewer: none
      }
    )
    (var-set next-application-id (+ application-id u1))
    (ok application-id)
  )
)

(define-public (conduct-credit-assessment
    (borrower principal)
    (credit-score uint)
    (debt-to-income uint)
    (notes (string-ascii 300)))
  (let
    (
      (assessment-date burn-block-height)
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= credit-score u850) (err u106))
    (asserts! (<= debt-to-income u100) (err u107))
    (map-set credit-assessments
      { borrower: borrower }
      {
        credit-score: credit-score,
        debt-to-income: debt-to-income,
        assessment-date: assessment-date,
        assessor: tx-sender,
        notes: notes
      }
    )
    (ok true)
  )
)

(define-public (register-collateral
    (equipment-type (string-ascii 100))
    (model (string-ascii 100))
    (serial-number (string-ascii 50))
    (appraised-value uint))
  (let
    (
      (collateral-id (var-get next-collateral-id))
      (appraisal-date burn-block-height)
    )
    (asserts! (> appraised-value u0) err-invalid-amount)
    (map-set collateral
      { collateral-id: collateral-id }
      {
        owner: tx-sender,
        equipment-type: equipment-type,
        model: model,
        serial-number: serial-number,
        appraised-value: appraised-value,
        appraisal-date: appraisal-date,
        status: "available"
      }
    )
    (var-set next-collateral-id (+ collateral-id u1))
    (ok collateral-id)
  )
)

(define-public (approve-loan
    (application-id uint)
    (interest-rate uint)
    (term-months uint)
    (collateral-id uint))
  (let
    (
      (application (unwrap! (map-get? loan-applications { application-id: application-id }) err-not-found))
      (collateral-info (unwrap! (map-get? collateral { collateral-id: collateral-id }) err-not-found))
      (loan-id (var-get next-loan-id))
      (start-date burn-block-height)
      (principal-amount (get requested-amount application))
      (monthly-payment (/ (* principal-amount (+ u100 interest-rate)) (* term-months u100)))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-eq (get status application) "pending") (err u108))
    (asserts! (is-eq (get status collateral-info) "available") (err u109))
    (asserts! (>= (get appraised-value collateral-info) principal-amount) err-insufficient-collateral)
    
    ;; Create loan record
    (map-set loans
      { loan-id: loan-id }
      {
        borrower: (get borrower application),
        principal-amount: principal-amount,
        interest-rate: interest-rate,
        term-months: term-months,
        monthly-payment: monthly-payment,
        start-date: start-date,
        status: "active",
        collateral-id: collateral-id
      }
    )
    
    ;; Initialize loan balance
    (map-set loan-balances
      { loan-id: loan-id }
      {
        remaining-principal: principal-amount,
        total-interest-paid: u0,
        last-payment-date: u0,
        next-due-date: (+ start-date u2016), ;; ~30 days in blocks
        payments-made: u0
      }
    )
    
    ;; Update application and collateral status
    (map-set loan-applications
      { application-id: application-id }
      (merge application { status: "approved" })
    )
    
    (map-set collateral
      { collateral-id: collateral-id }
      (merge collateral-info { status: "pledged" })
    )
    
    (var-set next-loan-id (+ loan-id u1))
    (ok loan-id)
  )
)

(define-public (make-payment (loan-id uint) (payment-amount uint))
  (let
    (
      (loan (unwrap! (map-get? loans { loan-id: loan-id }) err-not-found))
      (balance (unwrap! (map-get? loan-balances { loan-id: loan-id }) err-not-found))
      (payment-date burn-block-height)
      (payment-number (+ (get payments-made balance) u1))
      (interest-rate (get interest-rate loan))
      (interest-portion (/ (* (get remaining-principal balance) interest-rate) u1200)) ;; Monthly interest
      (principal-portion (- payment-amount interest-portion))
      (new-principal (- (get remaining-principal balance) principal-portion))
    )
    (asserts! (is-eq (get status loan) "active") err-loan-not-active)
    (asserts! (is-eq tx-sender (get borrower loan)) err-unauthorized)
    (asserts! (>= payment-amount (get monthly-payment loan)) err-invalid-amount)
    
    ;; Record payment
    (map-set payments
      { loan-id: loan-id, payment-number: payment-number }
      {
        amount: payment-amount,
        payment-date: payment-date,
        principal-portion: principal-portion,
        interest-portion: interest-portion,
        status: "completed"
      }
    )
    
    ;; Update loan balance
    (map-set loan-balances
      { loan-id: loan-id }
      (merge balance {
        remaining-principal: new-principal,
        total-interest-paid: (+ (get total-interest-paid balance) interest-portion),
        last-payment-date: payment-date,
        next-due-date: (+ payment-date u2016),
        payments-made: payment-number
      })
    )
    
    ;; Mark loan as paid off if principal is zero
    (if (is-eq new-principal u0)
      (map-set loans
        { loan-id: loan-id }
        (merge loan { status: "paid-off" })
      )
      true
    )
    
    (ok payment-number)
  )
)


;; title: equipment-lender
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

