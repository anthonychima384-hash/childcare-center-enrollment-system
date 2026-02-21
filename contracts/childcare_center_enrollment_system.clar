;; title: childcare_center_enrollment_system
;; version: 1.0.0
;; summary: Smart contract for Childcare Center Enrollment System

(define-constant contract-owner tx-sender)
(define-constant max-capacity u50)
(define-constant min-age u2)
(define-constant max-age u6)

(define-constant ERR-NOT-FOUND (err u1))
(define-constant ERR-UNAUTHORIZED (err u2))
(define-constant ERR-ENROLLMENT-FULL (err u3))
(define-constant ERR-INVALID-AGE (err u4))
(define-constant ERR-ALREADY-ENROLLED (err u5))
(define-constant ERR-INVALID-INPUT (err u6))
(define-constant ERR-NOT-ENROLLED (err u7))
(define-constant ERR-INSUFFICIENT-BALANCE (err u8))

(define-data-var total-enrolled uint u0)
(define-data-var monthly-fee uint u50000000)
(define-data-var contract-balance uint u0)

(define-map enrollments
  { child-id: uint }
  {
    child-name: (string-ascii 50),
    parent-address: principal,
    age-months: uint,
    enrollment-date: uint,
    status: (string-ascii 10),
    last-payment-date: uint,
    payment-balance: uint
  }
)

(define-map parents
  { parent-address: principal }
  {
    enrolled-children: (list 10 uint),
    total-paid: uint,
    account-active: bool
  }
)

(define-map waitlist
  { waitlist-id: uint }
  {
    child-name: (string-ascii 50),
    parent-address: principal,
    age-months: uint,
    join-date: uint,
    position: uint
  }
)

(define-map center-settings
  { setting-key: (string-ascii 20) }
  { value: uint }
)

(define-read-only (get-current-enrollment-count)
  (var-get total-enrolled)
)

(define-read-only (get-center-capacity)
  max-capacity
)

(define-read-only (get-available-slots)
  (- max-capacity (var-get total-enrolled))
)

(define-read-only (get-monthly-fee)
  (var-get monthly-fee)
)

(define-read-only (get-enrollment-info (child-id uint))
  (map-get? enrollments { child-id: child-id })
)

(define-read-only (get-parent-info (parent-address principal))
  (map-get? parents { parent-address: parent-address })
)

(define-read-only (is-child-enrolled (child-id uint))
  (is-some (map-get? enrollments { child-id: child-id }))
)

(define-public (enroll-child (child-id uint) (child-name (string-ascii 50)) (age-months uint))
  (let
    (
      (current-enrollment (var-get total-enrolled))
      (parent-data (map-get? parents { parent-address: tx-sender }))
    )
    (asserts! (and (>= age-months min-age) (<= age-months max-age)) ERR-INVALID-AGE)
    (asserts! (is-none (map-get? enrollments { child-id: child-id })) ERR-ALREADY-ENROLLED)
    (asserts! (< current-enrollment max-capacity) ERR-ENROLLMENT-FULL)
    
    (map-set enrollments
      { child-id: child-id }
      {
        child-name: child-name,
        parent-address: tx-sender,
        age-months: age-months,
        enrollment-date: burn-block-height,
        status: "active",
        last-payment-date: burn-block-height,
        payment-balance: u0
      }
    )
    
    (match parent-data
      existing-parent
      (map-set parents
        { parent-address: tx-sender }
        {
          enrolled-children: (unwrap! (as-max-len? (append (get enrolled-children existing-parent) child-id) u10) ERR-INVALID-INPUT),
          total-paid: (get total-paid existing-parent),
          account-active: true
        }
      )
      (map-set parents
        { parent-address: tx-sender }
        {
          enrolled-children: (unwrap! (as-max-len? (list child-id) u10) ERR-INVALID-INPUT),
          total-paid: u0,
          account-active: true
        }
      )
    )
    
    (var-set total-enrolled (+ current-enrollment u1))
    (ok true)
  )
)

(define-public (process-monthly-payment (child-id uint) (amount uint))
  (let
    (
      (enrollment (unwrap! (map-get? enrollments { child-id: child-id }) ERR-NOT-FOUND))
      (required-fee (var-get monthly-fee))
    )
    (asserts! (is-eq (get parent-address enrollment) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (>= amount required-fee) ERR-INSUFFICIENT-BALANCE)
    
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    (map-set enrollments
      { child-id: child-id }
      (merge enrollment
        {
          last-payment-date: burn-block-height,
          payment-balance: (if (> amount required-fee) (- amount required-fee) u0)
        }
      )
    )
    
    (var-set contract-balance (+ (var-get contract-balance) amount))
    (ok true)
  )
)

(define-public (unenroll-child (child-id uint))
  (let
    (
      (enrollment (unwrap! (map-get? enrollments { child-id: child-id }) ERR-NOT-FOUND))
      (parent-data (unwrap! (map-get? parents { parent-address: tx-sender }) ERR-UNAUTHORIZED))
    )
    (asserts! (is-eq (get parent-address enrollment) tx-sender) ERR-UNAUTHORIZED)
    
    (map-set enrollments
      { child-id: child-id }
      (merge enrollment { status: "unenrolled" })
    )
    
    (var-set total-enrolled (- (var-get total-enrolled) u1))
    (ok true)
  )
)

(define-public (add-to-waitlist (child-name (string-ascii 50)) (age-months uint))
  (let
    (
      (waitlist-id (var-get total-enrolled))
    )
    (asserts! (and (>= age-months min-age) (<= age-months max-age)) ERR-INVALID-AGE)
    
    (map-set waitlist
      { waitlist-id: waitlist-id }
      {
        child-name: child-name,
        parent-address: tx-sender,
        age-months: age-months,
        join-date: burn-block-height,
        position: (+ (var-get total-enrolled) u1)
      }
    )
    (ok waitlist-id)
  )
)

(define-public (update-monthly-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) ERR-UNAUTHORIZED)
    (var-set monthly-fee new-fee)
    (ok true)
  )
)

(define-public (withdraw-contract-balance (amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) ERR-UNAUTHORIZED)
    (asserts! (<= amount (var-get contract-balance)) ERR-INSUFFICIENT-BALANCE)
    (try! (as-contract (stx-transfer? amount tx-sender contract-owner)))
    (var-set contract-balance (- (var-get contract-balance) amount))
    (ok true)
  )
)
