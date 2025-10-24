(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-already-processed (err u104))

(define-map employees
  { employee: principal }
  {
    union-member: bool,
    union-local: (string-ascii 50),
    hourly-rate: uint,
    active: bool,
    total-earnings: uint
  }
)

(define-map payroll-records
  { record-id: uint }
  {
    employee: principal,
    production: (string-ascii 100),
    hours-worked: uint,
    gross-pay: uint,
    tax-withheld: uint,
    union-dues: uint,
    net-pay: uint,
    period-end: uint,
    processed: bool
  }
)

(define-map benefits
  { employee: principal, benefit-type: (string-ascii 50) }
  {
    active: bool,
    contribution: uint,
    last-updated: uint
  }
)

(define-data-var next-record-id uint u1)
(define-data-var total-payroll-processed uint u0)
(define-data-var total-taxes-withheld uint u0)

(define-public (register-employee (union-member bool) (union-local (string-ascii 50)) (hourly-rate uint))
  (begin
    (asserts! (> hourly-rate u0) err-invalid-amount)
    (map-set employees
      { employee: tx-sender }
      {
        union-member: union-member,
        union-local: union-local,
        hourly-rate: hourly-rate,
        active: true,
        total-earnings: u0
      }
    )
    (ok true)
  )
)

(define-public (process-payroll (employee principal) (production (string-ascii 100)) (hours-worked uint))
  (let
    (
      (record-id (var-get next-record-id))
      (employee-info (unwrap! (map-get? employees { employee: employee }) err-not-found))
      (gross-pay (* hours-worked (get hourly-rate employee-info)))
      (tax-withheld (/ (* gross-pay u22) u100))
      (union-dues (if (get union-member employee-info) (/ gross-pay u100) u0))
      (net-pay (- (- gross-pay tax-withheld) union-dues))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (get active employee-info) err-not-found)
    (asserts! (> hours-worked u0) err-invalid-amount)
    (map-set payroll-records
      { record-id: record-id }
      {
        employee: employee,
        production: production,
        hours-worked: hours-worked,
        gross-pay: gross-pay,
        tax-withheld: tax-withheld,
        union-dues: union-dues,
        net-pay: net-pay,
        period-end: stacks-block-height,
        processed: true
      }
    )
    (map-set employees
      { employee: employee }
      (merge employee-info { total-earnings: (+ (get total-earnings employee-info) gross-pay) })
    )
    (var-set next-record-id (+ record-id u1))
    (var-set total-payroll-processed (+ (var-get total-payroll-processed) gross-pay))
    (var-set total-taxes-withheld (+ (var-get total-taxes-withheld) tax-withheld))
    (ok record-id)
  )
)

(define-public (manage-benefit (employee principal) (benefit-type (string-ascii 50)) (active bool) (contribution uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set benefits
      { employee: employee, benefit-type: benefit-type }
      {
        active: active,
        contribution: contribution,
        last-updated: stacks-block-height
      }
    )
    (ok true)
  )
)

(define-read-only (get-employee (employee principal))
  (ok (map-get? employees { employee: employee }))
)

(define-read-only (get-payroll-record (record-id uint))
  (ok (map-get? payroll-records { record-id: record-id }))
)

(define-read-only (get-benefit (employee principal) (benefit-type (string-ascii 50)))
  (ok (map-get? benefits { employee: employee, benefit-type: benefit-type }))
)

(define-read-only (get-total-payroll-processed)
  (ok (var-get total-payroll-processed))
)

(define-read-only (get-total-taxes-withheld)
  (ok (var-get total-taxes-withheld))
)

