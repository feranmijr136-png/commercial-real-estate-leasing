(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-status (err u104))
(define-constant err-insufficient-qualification (err u105))

(define-map commercial-spaces
  { space-id: uint }
  {
    owner: principal,
    broker: principal,
    address: (string-ascii 300),
    square-footage: uint,
    monthly-rent: uint,
    deposit-required: uint,
    space-type: (string-ascii 50),
    is-available: bool,
    lease-terms-months: uint
  }
)

(define-map tenant-qualifications
  { tenant: principal, space-id: uint }
  {
    business-name: (string-ascii 200),
    annual-revenue: uint,
    credit-rating: (string-ascii 10),
    years-in-business: uint,
    application-date: uint,
    qualification-status: (string-ascii 20)
  }
)

(define-map lease-agreements
  { lease-id: uint }
  {
    space-id: uint,
    tenant: principal,
    broker: principal,
    start-date: uint,
    end-date: uint,
    monthly-rent: uint,
    security-deposit: uint,
    status: (string-ascii 20)
  }
)

(define-map occupancy-records
  { space-id: uint }
  {
    current-tenant: (optional principal),
    occupancy-start: (optional uint),
    occupancy-end: (optional uint),
    total-tenants-served: uint
  }
)

(define-data-var space-counter uint u0)
(define-data-var lease-counter uint u0)

(define-read-only (get-commercial-space (space-id uint))
  (map-get? commercial-spaces { space-id: space-id })
)

(define-read-only (get-tenant-qualification (tenant principal) (space-id uint))
  (map-get? tenant-qualifications { tenant: tenant, space-id: space-id })
)

(define-read-only (get-lease-agreement (lease-id uint))
  (map-get? lease-agreements { lease-id: lease-id })
)

(define-read-only (get-occupancy-record (space-id uint))
  (map-get? occupancy-records { space-id: space-id })
)

(define-public (list-commercial-space (broker principal) (address (string-ascii 300)) (square-footage uint) (monthly-rent uint) (deposit-required uint) (space-type (string-ascii 50)) (lease-terms-months uint))
  (let
    (
      (space-id (+ (var-get space-counter) u1))
    )
    (map-set commercial-spaces
      { space-id: space-id }
      {
        owner: tx-sender,
        broker: broker,
        address: address,
        square-footage: square-footage,
        monthly-rent: monthly-rent,
        deposit-required: deposit-required,
        space-type: space-type,
        is-available: true,
        lease-terms-months: lease-terms-months
      }
    )
    (map-set occupancy-records
      { space-id: space-id }
      {
        current-tenant: none,
        occupancy-start: none,
        occupancy-end: none,
        total-tenants-served: u0
      }
    )
    (var-set space-counter space-id)
    (ok space-id)
  )
)

(define-public (submit-qualification (space-id uint) (business-name (string-ascii 200)) (annual-revenue uint) (credit-rating (string-ascii 10)) (years-in-business uint))
  (let
    (
      (space (unwrap! (get-commercial-space space-id) err-not-found))
    )
    (asserts! (get is-available space) err-invalid-status)
    (asserts! (is-none (map-get? tenant-qualifications { tenant: tx-sender, space-id: space-id })) err-already-exists)
    (map-set tenant-qualifications
      { tenant: tx-sender, space-id: space-id }
      {
        business-name: business-name,
        annual-revenue: annual-revenue,
        credit-rating: credit-rating,
        years-in-business: years-in-business,
        application-date: stacks-block-height,
        qualification-status: "under-review"
      }
    )
    (ok true)
  )
)

(define-public (approve-qualification (tenant principal) (space-id uint))
  (let
    (
      (space (unwrap! (get-commercial-space space-id) err-not-found))
      (qualification (unwrap! (get-tenant-qualification tenant space-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get broker space)) err-unauthorized)
    (asserts! (is-eq (get qualification-status qualification) "under-review") err-invalid-status)
    (asserts! (>= (get annual-revenue qualification) (* (get monthly-rent space) u36)) err-insufficient-qualification)
    (asserts! (>= (get years-in-business qualification) u2) err-insufficient-qualification)
    (map-set tenant-qualifications
      { tenant: tenant, space-id: space-id }
      (merge qualification { qualification-status: "approved" })
    )
    (ok true)
  )
)

(define-public (negotiate-lease (space-id uint) (proposed-rent uint) (lease-duration-months uint))
  (let
    (
      (space (unwrap! (get-commercial-space space-id) err-not-found))
      (qualification (unwrap! (get-tenant-qualification tx-sender space-id) err-not-found))
      (lease-id (+ (var-get lease-counter) u1))
    )
    (asserts! (is-eq (get qualification-status qualification) "approved") err-unauthorized)
    (asserts! (get is-available space) err-invalid-status)
    (asserts! (>= proposed-rent (get monthly-rent space)) err-insufficient-qualification)
    (map-set lease-agreements
      { lease-id: lease-id }
      {
        space-id: space-id,
        tenant: tx-sender,
        broker: (get broker space),
        start-date: stacks-block-height,
        end-date: (+ stacks-block-height (* lease-duration-months u144)),
        monthly-rent: proposed-rent,
        security-deposit: (get deposit-required space),
        status: "negotiating"
      }
    )
    (var-set lease-counter lease-id)
    (ok lease-id)
  )
)

(define-public (finalize-lease (lease-id uint))
  (let
    (
      (lease (unwrap! (get-lease-agreement lease-id) err-not-found))
      (space (unwrap! (get-commercial-space (get space-id lease)) err-not-found))
      (occupancy (unwrap! (get-occupancy-record (get space-id lease)) err-not-found))
    )
    (asserts! (is-eq tx-sender (get broker lease)) err-unauthorized)
    (asserts! (is-eq (get status lease) "negotiating") err-invalid-status)
    (map-set lease-agreements
      { lease-id: lease-id }
      (merge lease { status: "active" })
    )
    (map-set commercial-spaces
      { space-id: (get space-id lease) }
      (merge space { is-available: false })
    )
    (map-set occupancy-records
      { space-id: (get space-id lease) }
      {
        current-tenant: (some (get tenant lease)),
        occupancy-start: (some (get start-date lease)),
        occupancy-end: (some (get end-date lease)),
        total-tenants-served: (+ (get total-tenants-served occupancy) u1)
      }
    )
    (ok true)
  )
)

(define-public (terminate-lease (lease-id uint))
  (let
    (
      (lease (unwrap! (get-lease-agreement lease-id) err-not-found))
      (space (unwrap! (get-commercial-space (get space-id lease)) err-not-found))
    )
    (asserts! (or (is-eq tx-sender (get tenant lease)) (is-eq tx-sender (get broker lease))) err-unauthorized)
    (asserts! (is-eq (get status lease) "active") err-invalid-status)
    (map-set lease-agreements
      { lease-id: lease-id }
      (merge lease { status: "terminated" })
    )
    (map-set commercial-spaces
      { space-id: (get space-id lease) }
      (merge space { is-available: true })
    )
    (map-set occupancy-records
      { space-id: (get space-id lease) }
      (merge (unwrap-panic (get-occupancy-record (get space-id lease))) {
        current-tenant: none,
        occupancy-start: none,
        occupancy-end: none
      })
    )
    (ok true)
  )
)
