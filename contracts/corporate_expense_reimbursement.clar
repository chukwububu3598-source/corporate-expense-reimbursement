;; title: corporate_expense_reimbursement
;; version: 1.0.0
;; summary: Smart contract for Corporate Expense Reimbursement

;; Error codes
(define-constant ERR-NOT-FOUND (err u100))
(define-constant ERR-UNAUTHORIZED (err u101))
(define-constant ERR-INVALID-AMOUNT (err u102))
(define-constant ERR-ALREADY-APPROVED (err u103))
(define-constant ERR-INSUFFICIENT-BALANCE (err u104))
(define-constant ERR-INVALID-STATUS (err u105))
(define-constant ERR-NOT-APPROVED (err u106))

;; Data structures
(define-map employees
  { employee-id: uint }
  {
    address: principal,
    department: (string-ascii 64),
    manager: principal,
    active: bool,
    created-at: uint
  }
)

(define-map expense-reports
  { report-id: uint }
  {
    employee-id: uint,
    amount: uint,
    description: (string-ascii 256),
    category: (string-ascii 32),
    receipt-hash: (string-ascii 64),
    status: (string-ascii 16),
    submitted-at: uint,
    approved-by: (optional principal),
    approved-at: (optional uint),
    reimbursed-at: (optional uint)
  }
)

(define-map approval-queue
  { report-id: uint }
  {
    pending: bool,
    requested-at: uint
  }
)

(define-map employee-balances
  { employee-id: uint }
  { balance: uint }
)

;; State variables
(define-data-var next-report-id uint u1)
(define-data-var next-employee-id uint u1)
(define-data-var contract-owner principal tx-sender)
(define-data-var company-reserve uint u0)

;; Register a new employee
(define-public (register-employee (address principal) (department (string-ascii 64)) (manager principal))
  (let ((employee-id (var-get next-employee-id)))
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
    (map-set employees
      { employee-id: employee-id }
      {
        address: address,
        department: department,
        manager: manager,
        active: true,
        created-at: burn-block-height
      }
    )
    (map-set employee-balances
      { employee-id: employee-id }
      { balance: u0 }
    )
    (var-set next-employee-id (+ employee-id u1))
    (ok employee-id)
  )
)

;; Submit an expense report
(define-public (submit-expense-report (employee-id uint) (amount uint) (description (string-ascii 256)) (category (string-ascii 32)) (receipt-hash (string-ascii 64)))
  (let ((report-id (var-get next-report-id)))
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (is-some (map-get? employees { employee-id: employee-id })) ERR-NOT-FOUND)
    (map-set expense-reports
      { report-id: report-id }
      {
        employee-id: employee-id,
        amount: amount,
        description: description,
        category: category,
        receipt-hash: receipt-hash,
        status: "submitted",
        submitted-at: burn-block-height,
        approved-by: none,
        approved-at: none,
        reimbursed-at: none
      }
    )
    (map-set approval-queue
      { report-id: report-id }
      {
        pending: true,
        requested-at: burn-block-height
      }
    )
    (var-set next-report-id (+ report-id u1))
    (ok report-id)
  )
)

;; Approve an expense report
(define-public (approve-expense-report (report-id uint))
  (let (
    (report (unwrap! (map-get? expense-reports { report-id: report-id }) ERR-NOT-FOUND))
    (employee (unwrap! (map-get? employees { employee-id: (get employee-id report) }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender (get manager employee)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status report) "submitted") ERR-INVALID-STATUS)
    (map-set expense-reports
      { report-id: report-id }
      (merge report {
        status: "approved",
        approved-by: (some tx-sender),
        approved-at: (some burn-block-height)
      })
    )
    (map-set approval-queue
      { report-id: report-id }
      {
        pending: false,
        requested-at: (unwrap-panic (get requested-at (map-get? approval-queue { report-id: report-id })))
      }
    )
    (ok true)
  )
)

;; Reject an expense report
(define-public (reject-expense-report (report-id uint) (reason (string-ascii 128)))
  (let ((report (unwrap! (map-get? expense-reports { report-id: report-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq (get status report) "submitted") ERR-INVALID-STATUS)
    (map-set expense-reports
      { report-id: report-id }
      (merge report {
        status: "rejected"
      })
    )
    (map-set approval-queue
      { report-id: report-id }
      {
        pending: false,
        requested-at: (unwrap-panic (get requested-at (map-get? approval-queue { report-id: report-id })))
      }
    )
    (ok true)
  )
)

;; Process reimbursement (requires approved status)
(define-public (process-reimbursement (report-id uint))
  (let (
    (report (unwrap! (map-get? expense-reports { report-id: report-id }) ERR-NOT-FOUND))
    (current-balance (unwrap-panic (map-get? employee-balances { employee-id: (get employee-id report) })))
  )
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status report) "approved") ERR-NOT-APPROVED)
    (asserts! (>= (var-get company-reserve) (get amount report)) ERR-INSUFFICIENT-BALANCE)
    (map-set expense-reports
      { report-id: report-id }
      (merge report {
        status: "reimbursed",
        reimbursed-at: (some burn-block-height)
      })
    )
    (map-set employee-balances
      { employee-id: (get employee-id report) }
      {
        balance: (+ (get balance current-balance) (get amount report))
      }
    )
    (var-set company-reserve (- (var-get company-reserve) (get amount report)))
    (ok true)
  )
)

;; Query expense report details
(define-read-only (get-expense-report (report-id uint))
  (map-get? expense-reports { report-id: report-id })
)

;; Query employee information
(define-read-only (get-employee (employee-id uint))
  (map-get? employees { employee-id: employee-id })
)

;; Query employee balance
(define-read-only (get-employee-balance (employee-id uint))
  (map-get? employee-balances { employee-id: employee-id })
)

;; Query company reserve
(define-read-only (get-company-reserve)
  (ok (var-get company-reserve))
)

;; Add funds to company reserve
(define-public (fund-company-reserve (amount uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (var-set company-reserve (+ (var-get company-reserve) amount))
    (ok true)
  )
)
