;; Donation Transparency Tracker
;; Transparent charity donation tracking with impact reporting

(define-constant err-not-authorized (err u101))
(define-constant err-not-found (err u102))
(define-constant err-insufficient-funds (err u103))

(define-data-var donation-counter uint u0)
(define-data-var project-counter uint u0)

(define-map donations
  uint
  { donor: principal, amount: uint, project-id: (optional uint), timestamp: uint, allocated: bool }
)

(define-map projects
  uint
  { charity: principal, name: (string-ascii 100), target: uint, raised: uint, spent: uint, active: bool }
)

(define-map spending-records
  { project-id: uint, record-id: uint }
  { amount: uint, description: (string-utf8 200), timestamp: uint }
)

(define-map impact-reports
  uint
  { beneficiaries: uint, outcomes: (string-utf8 500), verification: (string-ascii 100) }
)

(define-read-only (get-donation (donation-id uint))
  (map-get? donations donation-id)
)

(define-read-only (get-project (project-id uint))
  (map-get? projects project-id)
)

(define-read-only (get-impact-report (project-id uint))
  (map-get? impact-reports project-id)
)

(define-public (create-project (name (string-ascii 100)) (target uint))
  (let ((project-id (+ (var-get project-counter) u1)))
    (map-set projects project-id {
      charity: tx-sender,
      name: name,
      target: target,
      raised: u0,
      spent: u0,
      active: true
    })
    (var-set project-counter project-id)
    (ok project-id)
  )
)

(define-public (receive-donation (project-id uint) (amount uint))
  (let
    ((donation-id (+ (var-get donation-counter) u1))
     (project (unwrap! (map-get? projects project-id) err-not-found)))
    (map-set donations donation-id {
      donor: tx-sender,
      amount: amount,
      project-id: (some project-id),
      timestamp: stacks-block-height,
      allocated: false
    })
    (map-set projects project-id
      (merge project { raised: (+ (get raised project) amount) })
    )
    (var-set donation-counter donation-id)
    (ok donation-id)
  )
)

(define-public (allocate-funds (donation-id uint))
  (let ((donation (unwrap! (map-get? donations donation-id) err-not-found)))
    (asserts! (is-eq (get donor donation) tx-sender) err-not-authorized)
    (map-set donations donation-id (merge donation { allocated: true }))
    (ok true)
  )
)

(define-public (record-spending (project-id uint) (record-id uint) (amount uint) (description (string-utf8 200)))
  (let ((project (unwrap! (map-get? projects project-id) err-not-found)))
    (asserts! (is-eq (get charity project) tx-sender) err-not-authorized)
    (asserts! (<= (+ (get spent project) amount) (get raised project)) err-insufficient-funds)
    (map-set spending-records
      { project-id: project-id, record-id: record-id }
      { amount: amount, description: description, timestamp: stacks-block-height }
    )
    (map-set projects project-id
      (merge project { spent: (+ (get spent project) amount) })
    )
    (ok true)
  )
)

(define-public (generate-impact-report (project-id uint) (beneficiaries uint) (outcomes (string-utf8 500)) (verification (string-ascii 100)))
  (let ((project (unwrap! (map-get? projects project-id) err-not-found)))
    (asserts! (is-eq (get charity project) tx-sender) err-not-authorized)
    (map-set impact-reports project-id {
      beneficiaries: beneficiaries,
      outcomes: outcomes,
      verification: verification
    })
    (ok true)
  )
)

(define-public (close-project (project-id uint))
  (let ((project (unwrap! (map-get? projects project-id) err-not-found)))
    (asserts! (is-eq (get charity project) tx-sender) err-not-authorized)
    (map-set projects project-id (merge project { active: false }))
    (ok true)
  )
)
