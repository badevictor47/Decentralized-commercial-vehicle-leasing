;; Vehicle Lease Manager Contract
;; Manages commercial vehicle leasing with insurance, maintenance, and payment automation

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-status (err u103))
(define-constant err-insufficient-funds (err u104))
(define-constant err-invalid-params (err u105))

(define-data-var vehicle-nonce uint u0)
(define-data-var lease-nonce uint u0)
(define-data-var platform-fee-percent uint u3)

(define-constant status-available u1)
(define-constant status-leased u2)
(define-constant status-maintenance u3)
(define-constant status-inactive u4)

(define-constant lease-active u1)
(define-constant lease-completed u2)
(define-constant lease-disputed u3)
(define-constant lease-cancelled u4)

;; Vehicle Listings
(define-map vehicles
  { vehicle-id: uint }
  {
    owner: principal,
    vehicle-type: (string-ascii 50),
    make-model: (string-ascii 100),
    year: uint,
    daily-rate: uint,
    location: (string-ascii 100),
    status: uint,
    insurance-policy: (string-ascii 100),
    insurance-verified: bool,
    total-leases: uint,
    created-at: uint
  }
)

;; Lease Agreements
(define-map leases
  { lease-id: uint }
  {
    vehicle-id: uint,
    lessee: principal,
    lessor: principal,
    start-date: uint,
    end-date: uint,
    daily-rate: uint,
    total-amount: uint,
    deposit-amount: uint,
    insurance-proof: (string-ascii 100),
    status: uint,
    actual-return: (optional uint),
    damage-reported: bool,
    created-at: uint
  }
)

;; Maintenance Records
(define-map maintenance-records
  { vehicle-id: uint, record-id: uint }
  {
    description: (string-ascii 200),
    cost: uint,
    performed-at: uint,
    performed-by: principal
  }
)

(define-map vehicle-maintenance-count
  { vehicle-id: uint }
  { count: uint }
)

;; Insurance Policies
(define-map insurance-policies
  { vehicle-id: uint }
  {
    provider: (string-ascii 100),
    policy-number: (string-ascii 100),
    expiry-date: uint,
    coverage-amount: uint,
    verified: bool
  }
)

;; Payment Escrow
(define-map escrow-balances
  { lease-id: uint }
  { amount: uint }
)

(define-map user-balances
  { user: principal }
  { balance: uint }
)

;; Read-only functions
(define-read-only (get-vehicle (vehicle-id uint))
  (map-get? vehicles { vehicle-id: vehicle-id })
)

(define-read-only (get-lease (lease-id uint))
  (map-get? leases { lease-id: lease-id })
)

(define-read-only (get-insurance-policy (vehicle-id uint))
  (map-get? insurance-policies { vehicle-id: vehicle-id })
)

(define-read-only (get-user-balance (user principal))
  (default-to u0 (get balance (map-get? user-balances { user: user })))
)

(define-read-only (get-escrow-balance (lease-id uint))
  (default-to u0 (get amount (map-get? escrow-balances { lease-id: lease-id })))
)

;; Public functions

;; List a vehicle for lease
(define-public (list-vehicle
  (vehicle-type (string-ascii 50))
  (make-model (string-ascii 100))
  (year uint)
  (daily-rate uint)
  (location (string-ascii 100))
  (insurance-policy (string-ascii 100))
)
  (let
    (
      (vehicle-id (+ (var-get vehicle-nonce) u1))
    )
    (asserts! (> daily-rate u0) err-invalid-params)
    (asserts! (> year u1990) err-invalid-params)
    
    (map-set vehicles
      { vehicle-id: vehicle-id }
      {
        owner: tx-sender,
        vehicle-type: vehicle-type,
        make-model: make-model,
        year: year,
        daily-rate: daily-rate,
        location: location,
        status: status-available,
        insurance-policy: insurance-policy,
        insurance-verified: false,
        total-leases: u0,
        created-at: block-height
      }
    )
    
    (var-set vehicle-nonce vehicle-id)
    (ok vehicle-id)
  )
)

;; Add insurance policy
(define-public (add-insurance-policy
  (vehicle-id uint)
  (provider (string-ascii 100))
  (policy-number (string-ascii 100))
  (expiry-date uint)
  (coverage-amount uint)
)
  (let
    (
      (vehicle (unwrap! (map-get? vehicles { vehicle-id: vehicle-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get owner vehicle)) err-unauthorized)
    
    (map-set insurance-policies
      { vehicle-id: vehicle-id }
      {
        provider: provider,
        policy-number: policy-number,
        expiry-date: expiry-date,
        coverage-amount: coverage-amount,
        verified: false
      }
    )
    (ok true)
  )
)

;; Verify insurance (admin only)
(define-public (verify-insurance (vehicle-id uint))
  (let
    (
      (vehicle (unwrap! (map-get? vehicles { vehicle-id: vehicle-id }) err-not-found))
      (policy (unwrap! (map-get? insurance-policies { vehicle-id: vehicle-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set insurance-policies
      { vehicle-id: vehicle-id }
      (merge policy { verified: true })
    )
    
    (map-set vehicles
      { vehicle-id: vehicle-id }
      (merge vehicle { insurance-verified: true })
    )
    (ok true)
  )
)

;; Create lease agreement
(define-public (create-lease
  (vehicle-id uint)
  (start-date uint)
  (end-date uint)
  (insurance-proof (string-ascii 100))
)
  (let
    (
      (vehicle (unwrap! (map-get? vehicles { vehicle-id: vehicle-id }) err-not-found))
      (lease-id (+ (var-get lease-nonce) u1))
      (duration (- end-date start-date))
      (total-amount (* duration (get daily-rate vehicle)))
      (deposit-amount (/ (* total-amount u20) u100))
      (total-required (+ total-amount deposit-amount))
      (lessee-balance (get-user-balance tx-sender))
    )
    (asserts! (is-eq (get status vehicle) status-available) err-invalid-status)
    (asserts! (get insurance-verified vehicle) err-invalid-params)
    (asserts! (> end-date start-date) err-invalid-params)
    (asserts! (>= lessee-balance total-required) err-insufficient-funds)
    
    ;; Transfer to escrow
    (map-set user-balances
      { user: tx-sender }
      { balance: (- lessee-balance total-required) }
    )
    
    (map-set escrow-balances
      { lease-id: lease-id }
      { amount: total-required }
    )
    
    ;; Create lease
    (map-set leases
      { lease-id: lease-id }
      {
        vehicle-id: vehicle-id,
        lessee: tx-sender,
        lessor: (get owner vehicle),
        start-date: start-date,
        end-date: end-date,
        daily-rate: (get daily-rate vehicle),
        total-amount: total-amount,
        deposit-amount: deposit-amount,
        insurance-proof: insurance-proof,
        status: lease-active,
        actual-return: none,
        damage-reported: false,
        created-at: block-height
      }
    )
    
    ;; Update vehicle status
    (map-set vehicles
      { vehicle-id: vehicle-id }
      (merge vehicle {
        status: status-leased,
        total-leases: (+ (get total-leases vehicle) u1)
      })
    )
    
    (var-set lease-nonce lease-id)
    (ok lease-id)
  )
)

;; Complete lease and release payment
(define-public (complete-lease (lease-id uint) (damage-reported bool))
  (let
    (
      (lease (unwrap! (map-get? leases { lease-id: lease-id }) err-not-found))
      (vehicle (unwrap! (map-get? vehicles { vehicle-id: (get vehicle-id lease) }) err-not-found))
      (escrow (get-escrow-balance lease-id))
      (platform-fee (/ (* (get total-amount lease) (var-get platform-fee-percent)) u100))
      (deposit-return (if damage-reported u0 (get deposit-amount lease)))
      (lessor-payment (- (get total-amount lease) platform-fee))
      (lessor-balance (get-user-balance (get lessor lease)))
      (lessee-balance (get-user-balance (get lessee lease)))
      (owner-balance (get-user-balance contract-owner))
    )
    (asserts! (is-eq tx-sender (get lessor lease)) err-unauthorized)
    (asserts! (is-eq (get status lease) lease-active) err-invalid-status)
    
    ;; Pay lessor
    (map-set user-balances
      { user: (get lessor lease) }
      { balance: (+ lessor-balance lessor-payment) }
    )
    
    ;; Return deposit to lessee if no damage
    (if (> deposit-return u0)
      (map-set user-balances
        { user: (get lessee lease) }
        { balance: (+ lessee-balance deposit-return) }
      )
      true
    )
    
    ;; Platform fee
    (map-set user-balances
      { user: contract-owner }
      { balance: (+ owner-balance platform-fee) }
    )
    
    ;; Clear escrow
    (map-delete escrow-balances { lease-id: lease-id })
    
    ;; Update lease
    (map-set leases
      { lease-id: lease-id }
      (merge lease {
        status: lease-completed,
        actual-return: (some block-height),
        damage-reported: damage-reported
      })
    )
    
    ;; Update vehicle status
    (map-set vehicles
      { vehicle-id: (get vehicle-id lease) }
      (merge vehicle { status: status-available })
    )
    
    (ok true)
  )
)

;; Add maintenance record
(define-public (add-maintenance-record
  (vehicle-id uint)
  (description (string-ascii 200))
  (cost uint)
)
  (let
    (
      (vehicle (unwrap! (map-get? vehicles { vehicle-id: vehicle-id }) err-not-found))
      (record-count (default-to u0 (get count (map-get? vehicle-maintenance-count { vehicle-id: vehicle-id }))))
      (new-count (+ record-count u1))
    )
    (asserts! (is-eq tx-sender (get owner vehicle)) err-unauthorized)
    
    (map-set maintenance-records
      { vehicle-id: vehicle-id, record-id: new-count }
      {
        description: description,
        cost: cost,
        performed-at: block-height,
        performed-by: tx-sender
      }
    )
    
    (map-set vehicle-maintenance-count
      { vehicle-id: vehicle-id }
      { count: new-count }
    )
    
    (ok new-count)
  )
)

;; Update vehicle status
(define-public (update-vehicle-status (vehicle-id uint) (new-status uint))
  (let
    (
      (vehicle (unwrap! (map-get? vehicles { vehicle-id: vehicle-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get owner vehicle)) err-unauthorized)
    
    (map-set vehicles
      { vehicle-id: vehicle-id }
      (merge vehicle { status: new-status })
    )
    (ok true)
  )
)

;; Deposit funds
(define-public (deposit (amount uint))
  (let
    (
      (current-balance (get-user-balance tx-sender))
    )
    (asserts! (> amount u0) err-invalid-params)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    (map-set user-balances
      { user: tx-sender }
      { balance: (+ current-balance amount) }
    )
    (ok true)
  )
)

;; Withdraw funds
(define-public (withdraw (amount uint))
  (let
    (
      (current-balance (get-user-balance tx-sender))
    )
    (asserts! (> amount u0) err-invalid-params)
    (asserts! (>= current-balance amount) err-insufficient-funds)
    
    (try! (as-contract (stx-transfer? amount tx-sender tx-sender)))
    
    (map-set user-balances
      { user: tx-sender }
      { balance: (- current-balance amount) }
    )
    (ok true)
  )
)

;; Set platform fee (admin only)
(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee u10) err-invalid-params)
    (var-set platform-fee-percent new-fee)
    (ok true)
  )
)


;; title: vehicle-lease-manager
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

