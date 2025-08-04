;; Smart Contract Royalty Management
;; A comprehensive royalty distribution system for digital assets

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-PERCENTAGE (err u103))
(define-constant ERR-INSUFFICIENT-BALANCE (err u104))
(define-constant ERR-UNAUTHORIZED (err u105))
(define-constant ERR-INVALID-AMOUNT (err u106))
(define-constant ERR-ZERO-AMOUNT (err u107))

;; Data Variables
(define-data-var contract-enabled bool true)
(define-data-var total-royalties-distributed uint u0)
(define-data-var platform-fee-percentage uint u250) ;; 2.5% in basis points

;; Data Maps
(define-map royalty-recipients
  { asset-id: uint }
  {
    creator: principal,
    total-recipients: uint,
    total-percentage: uint,
    is-active: bool
  }
)

(define-map recipient-details
  { asset-id: uint, recipient: principal }
  {
    percentage: uint,
    total-earned: uint,
    is-active: bool
  }
)

(define-map asset-metadata
  { asset-id: uint }
  {
    name: (string-ascii 64),
    creator: principal,
    creation-block: uint,
    total-sales: uint,
    total-royalties: uint
  }
)

(define-map user-balances
  { user: principal }
  { balance: uint }
)

;; Authorization Map
(define-map authorized-operators
  { operator: principal }
  { authorized: bool }
)

;; Read-only functions
(define-read-only (get-contract-info)
  {
    owner: CONTRACT-OWNER,
    enabled: (var-get contract-enabled),
    total-distributed: (var-get total-royalties-distributed),
    platform-fee: (var-get platform-fee-percentage)
  }
)

(define-read-only (get-royalty-info (asset-id uint))
  (map-get? royalty-recipients { asset-id: asset-id })
)

(define-read-only (get-recipient-info (asset-id uint) (recipient principal))
  (map-get? recipient-details { asset-id: asset-id, recipient: recipient })
)

(define-read-only (get-asset-metadata (asset-id uint))
  (map-get? asset-metadata { asset-id: asset-id })
)

(define-read-only (get-user-balance (user principal))
  (default-to u0 (get balance (map-get? user-balances { user: user })))
)

(define-read-only (is-authorized-operator (operator principal))
  (default-to false (get authorized (map-get? authorized-operators { operator: operator })))
)

(define-read-only (calculate-royalty-distribution (asset-id uint) (sale-amount uint))
  (let (
    (royalty-info (unwrap! (get-royalty-info asset-id) (err ERR-NOT-FOUND)))
    (platform-fee (/ (* sale-amount (var-get platform-fee-percentage)) u10000))
    (royalty-amount (- sale-amount platform-fee))
  )
    (ok {
      platform-fee: platform-fee,
      royalty-amount: royalty-amount,
      total-recipients: (get total-recipients royalty-info)
    })
  )
)

;; Private functions
(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT-OWNER)
)

(define-private (is-authorized)
  (or (is-contract-owner) (is-authorized-operator tx-sender))
)

(define-private (validate-percentage (percentage uint))
  (and (> percentage u0) (<= percentage u10000))
)

;; Public functions

;; Contract management
(define-public (set-contract-enabled (enabled bool))
  (begin
    (asserts! (is-contract-owner) ERR-OWNER-ONLY)
    (var-set contract-enabled enabled)
    (ok enabled)
  )
)

(define-public (set-platform-fee (fee-percentage uint))
  (begin
    (asserts! (is-contract-owner) ERR-OWNER-ONLY)
    (asserts! (<= fee-percentage u1000) ERR-INVALID-PERCENTAGE)
    (var-set platform-fee-percentage fee-percentage)
    (ok fee-percentage)
  )
)

(define-public (authorize-operator (operator principal))
  (begin
    (asserts! (is-contract-owner) ERR-OWNER-ONLY)
    (map-set authorized-operators { operator: operator } { authorized: true })
    (ok true)
  )
)

(define-public (revoke-operator (operator principal))
  (begin
    (asserts! (is-contract-owner) ERR-OWNER-ONLY)
    (map-set authorized-operators { operator: operator } { authorized: false })
    (ok true)
  )
)

;; Asset and royalty management
(define-public (register-asset (asset-id uint) (name (string-ascii 64)))
  (let (
    (existing-asset (get-asset-metadata asset-id))
  )
    (asserts! (var-get contract-enabled) ERR-UNAUTHORIZED)
    (asserts! (is-none existing-asset) ERR-ALREADY-EXISTS)
    
    (map-set asset-metadata
      { asset-id: asset-id }
      {
        name: name,
        creator: tx-sender,
        creation-block: block-height,
        total-sales: u0,
        total-royalties: u0
      }
    )
    
    (map-set royalty-recipients
      { asset-id: asset-id }
      {
        creator: tx-sender,
        total-recipients: u0,
        total-percentage: u0,
        is-active: true
      }
    )
    
    (ok asset-id)
  )
)

(define-public (add-royalty-recipient (asset-id uint) (recipient principal) (percentage uint))
  (let (
    (asset-info (unwrap! (get-asset-metadata asset-id) ERR-NOT-FOUND))
    (royalty-info (unwrap! (get-royalty-info asset-id) ERR-NOT-FOUND))
    (existing-recipient (get-recipient-info asset-id recipient))
    (new-total-percentage (+ (get total-percentage royalty-info) percentage))
  )
    (asserts! (var-get contract-enabled) ERR-UNAUTHORIZED)
    (asserts! (is-eq tx-sender (get creator asset-info)) ERR-UNAUTHORIZED)
    (asserts! (validate-percentage percentage) ERR-INVALID-PERCENTAGE)
    (asserts! (is-none existing-recipient) ERR-ALREADY-EXISTS)
    (asserts! (<= new-total-percentage u10000) ERR-INVALID-PERCENTAGE)
    
    (map-set recipient-details
      { asset-id: asset-id, recipient: recipient }
      {
        percentage: percentage,
        total-earned: u0,
        is-active: true
      }
    )
    
    (map-set royalty-recipients
      { asset-id: asset-id }
      (merge royalty-info {
        total-recipients: (+ (get total-recipients royalty-info) u1),
        total-percentage: new-total-percentage
      })
    )
    
    (ok true)
  )
)

(define-public (update-recipient-percentage (asset-id uint) (recipient principal) (new-percentage uint))
  (let (
    (asset-info (unwrap! (get-asset-metadata asset-id) ERR-NOT-FOUND))
    (royalty-info (unwrap! (get-royalty-info asset-id) ERR-NOT-FOUND))
    (recipient-info (unwrap! (get-recipient-info asset-id recipient) ERR-NOT-FOUND))
    (percentage-diff (- new-percentage (get percentage recipient-info)))
    (new-total-percentage (+ (get total-percentage royalty-info) percentage-diff))
  )
    (asserts! (var-get contract-enabled) ERR-UNAUTHORIZED)
    (asserts! (is-eq tx-sender (get creator asset-info)) ERR-UNAUTHORIZED)
    (asserts! (validate-percentage new-percentage) ERR-INVALID-PERCENTAGE)
    (asserts! (<= new-total-percentage u10000) ERR-INVALID-PERCENTAGE)
    
    (map-set recipient-details
      { asset-id: asset-id, recipient: recipient }
      (merge recipient-info { percentage: new-percentage })
    )
    
    (map-set royalty-recipients
      { asset-id: asset-id }
      (merge royalty-info { total-percentage: new-total-percentage })
    )
    
    (ok true)
  )
)

;; Royalty distribution
(define-public (distribute-royalties (asset-id uint) (sale-amount uint))
  (let (
    (asset-info (unwrap! (get-asset-metadata asset-id) ERR-NOT-FOUND))
    (royalty-info (unwrap! (get-royalty-info asset-id) ERR-NOT-FOUND))
    (distribution-info (unwrap! (calculate-royalty-distribution asset-id sale-amount) ERR-INVALID-AMOUNT))
    (platform-fee (get platform-fee distribution-info))
    (royalty-amount (get royalty-amount distribution-info))
  )
    (asserts! (var-get contract-enabled) ERR-UNAUTHORIZED)
    (asserts! (is-authorized) ERR-UNAUTHORIZED)
    (asserts! (> sale-amount u0) ERR-ZERO-AMOUNT)
    (asserts! (get is-active royalty-info) ERR-UNAUTHORIZED)
    
    ;; Update asset metadata
    (map-set asset-metadata
      { asset-id: asset-id }
      (merge asset-info {
        total-sales: (+ (get total-sales asset-info) u1),
        total-royalties: (+ (get total-royalties asset-info) royalty-amount)
      })
    )
    
    ;; Update total distributed
    (var-set total-royalties-distributed 
      (+ (var-get total-royalties-distributed) royalty-amount))
    
    ;; Credit platform fee to contract owner
    (if (> platform-fee u0)
      (map-set user-balances
        { user: CONTRACT-OWNER }
        { balance: (+ (get-user-balance CONTRACT-OWNER) platform-fee) }
      )
      true
    )
    
    (ok {
      asset-id: asset-id,
      sale-amount: sale-amount,
      platform-fee: platform-fee,
      royalty-amount: royalty-amount,
      recipients: (get total-recipients royalty-info)
    })
  )
)

(define-public (claim-royalties (asset-id uint))
  (let (
    (recipient-info (unwrap! (get-recipient-info asset-id tx-sender) ERR-NOT-FOUND))
    (earned-amount (get total-earned recipient-info))
  )
    (asserts! (var-get contract-enabled) ERR-UNAUTHORIZED)
    (asserts! (> earned-amount u0) ERR-ZERO-AMOUNT)
    (asserts! (get is-active recipient-info) ERR-UNAUTHORIZED)
    
    ;; Reset earned amount
    (map-set recipient-details
      { asset-id: asset-id, recipient: tx-sender }
      (merge recipient-info { total-earned: u0 })
    )
    
    ;; Credit to user balance
    (map-set user-balances
      { user: tx-sender }
      { balance: (+ (get-user-balance tx-sender) earned-amount) }
    )
    
    (ok earned-amount)
  )
)

(define-public (withdraw-balance (amount uint))
  (let (
    (current-balance (get-user-balance tx-sender))
  )
    (asserts! (var-get contract-enabled) ERR-UNAUTHORIZED)
    (asserts! (> amount u0) ERR-ZERO-AMOUNT)
    (asserts! (>= current-balance amount) ERR-INSUFFICIENT-BALANCE)
    
    (map-set user-balances
      { user: tx-sender }
      { balance: (- current-balance amount) }
    )
    
    (ok amount)
  )
)