
;; title: water-allocation
;; version: 1.0
;; summary: Irrigation Water Rights Management System
;; description: A smart contract for managing water allocation, usage monitoring, rights trading, and conservation compliance

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_ALLOCATION (err u101))
(define-constant ERR_INSUFFICIENT_RIGHTS (err u102))
(define-constant ERR_INVALID_USAGE (err u103))
(define-constant ERR_ALREADY_EXISTS (err u104))
(define-constant ERR_NOT_FOUND (err u105))
(define-constant ERR_COMPLIANCE_VIOLATION (err u106))
(define-constant ERR_INVALID_PRICE (err u107))
(define-constant CONSERVATION_THRESHOLD u80) ;; 80% usage triggers conservation mode
(define-constant MAX_ALLOCATION u10000) ;; Maximum allocation per entity

;; data vars
(define-data-var total-allocated uint u0)
(define-data-var conservation-mode bool false)
(define-data-var current-season uint u1)

;; data maps
(define-map water-rights
  principal
  {
    allocation: uint,
    used: uint,
    last-updated: uint,
    active: bool,
    conservation-compliant: bool
  }
)

(define-map usage-history
  { owner: principal, season: uint }
  {
    total-used: uint,
    efficiency-rating: uint,
    violations: uint
  }
)

(define-map trade-orders
  uint
  {
    seller: principal,
    amount: uint,
    price: uint,
    active: bool,
    created-at: uint
  }
)

(define-data-var next-trade-id uint u1)

;; public functions

;; Allocate water rights to a new entity
(define-public (allocate-rights (recipient principal) (amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (and (> amount u0) (<= amount MAX_ALLOCATION)) ERR_INVALID_ALLOCATION)
    (asserts! (is-none (map-get? water-rights recipient)) ERR_ALREADY_EXISTS)
    
    (map-set water-rights recipient {
      allocation: amount,
      used: u0,
      last-updated: stacks-block-height,
      active: true,
      conservation-compliant: true
    })
    
    (var-set total-allocated (+ (var-get total-allocated) amount))
    (ok amount)
  )
)

;; Record water usage
(define-public (record-usage (amount uint))
  (let (
    (current-rights (unwrap! (map-get? water-rights tx-sender) ERR_NOT_FOUND))
    (new-used (+ (get used current-rights) amount))
  )
    (asserts! (get active current-rights) ERR_UNAUTHORIZED)
    (asserts! (<= new-used (get allocation current-rights)) ERR_INSUFFICIENT_RIGHTS)
    (asserts! (> amount u0) ERR_INVALID_USAGE)
    
    (map-set water-rights tx-sender 
      (merge current-rights {
        used: new-used,
        last-updated: stacks-block-height
      })
    )
    
    ;; Update seasonal usage history
    (let (
      (season-key { owner: tx-sender, season: (var-get current-season) })
      (current-history (default-to 
        { total-used: u0, efficiency-rating: u100, violations: u0 }
        (map-get? usage-history season-key)
      ))
    )
      (map-set usage-history season-key
        (merge current-history {
          total-used: (+ (get total-used current-history) amount)
        })
      )
    )
    
    ;; Check conservation compliance
    (try! (check-conservation-compliance tx-sender))
    
    (ok new-used)
  )
)

;; Transfer water rights
(define-public (transfer-rights (recipient principal) (amount uint))
  (let (
    (sender-rights (unwrap! (map-get? water-rights tx-sender) ERR_NOT_FOUND))
    (recipient-rights (default-to 
      { allocation: u0, used: u0, last-updated: u0, active: false, conservation-compliant: true }
      (map-get? water-rights recipient)
    ))
  )
    (asserts! (get active sender-rights) ERR_UNAUTHORIZED)
    (asserts! (>= (get allocation sender-rights) amount) ERR_INSUFFICIENT_RIGHTS)
    (asserts! (> amount u0) ERR_INVALID_ALLOCATION)
    
    ;; Update sender
    (map-set water-rights tx-sender
      (merge sender-rights {
        allocation: (- (get allocation sender-rights) amount)
      })
    )
    
    ;; Update or create recipient
    (map-set water-rights recipient
      (merge recipient-rights {
        allocation: (+ (get allocation recipient-rights) amount),
        active: true,
        last-updated: stacks-block-height
      })
    )
    
    (ok amount)
  )
)

;; Create trade order
(define-public (create-trade-order (amount uint) (price uint))
  (let (
    (sender-rights (unwrap! (map-get? water-rights tx-sender) ERR_NOT_FOUND))
    (trade-id (var-get next-trade-id))
  )
    (asserts! (get active sender-rights) ERR_UNAUTHORIZED)
    (asserts! (>= (get allocation sender-rights) amount) ERR_INSUFFICIENT_RIGHTS)
    (asserts! (and (> amount u0) (> price u0)) ERR_INVALID_PRICE)
    
    (map-set trade-orders trade-id {
      seller: tx-sender,
      amount: amount,
      price: price,
      active: true,
      created-at: stacks-block-height
    })
    
    (var-set next-trade-id (+ trade-id u1))
    (ok trade-id)
  )
)

;; Execute trade order
(define-public (execute-trade (trade-id uint))
  (let (
    (trade-order (unwrap! (map-get? trade-orders trade-id) ERR_NOT_FOUND))
    (seller (get seller trade-order))
    (amount (get amount trade-order))
    (seller-rights (unwrap! (map-get? water-rights seller) ERR_NOT_FOUND))
    (buyer-rights (default-to 
      { allocation: u0, used: u0, last-updated: u0, active: false, conservation-compliant: true }
      (map-get? water-rights tx-sender)
    ))
  )
    (asserts! (get active trade-order) ERR_NOT_FOUND)
    (asserts! (not (is-eq tx-sender seller)) ERR_UNAUTHORIZED)
    (asserts! (>= (get allocation seller-rights) amount) ERR_INSUFFICIENT_RIGHTS)
    
    ;; Execute the transfer from seller to buyer
    (map-set water-rights seller
      (merge seller-rights {
        allocation: (- (get allocation seller-rights) amount)
      })
    )
    
    (map-set water-rights tx-sender
      (merge buyer-rights {
        allocation: (+ (get allocation buyer-rights) amount),
        active: true,
        last-updated: stacks-block-height
      })
    )
    
    ;; Deactivate trade order
    (map-set trade-orders trade-id
      (merge trade-order { active: false })
    )
    
    (ok amount)
  )
)

;; Admin function to advance season
(define-public (advance-season)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (var-set current-season (+ (var-get current-season) u1))
    (ok (var-get current-season))
  )
)

;; Admin function to toggle conservation mode
(define-public (set-conservation-mode (enabled bool))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (var-set conservation-mode enabled)
    (ok enabled)
  )
)

;; read only functions

;; Get water rights for an entity
(define-read-only (get-water-rights (owner principal))
  (map-get? water-rights owner)
)

;; Get usage efficiency for current season
(define-read-only (get-usage-efficiency (owner principal))
  (let (
    (rights (map-get? water-rights owner))
    (season-usage (map-get? usage-history 
      { owner: owner, season: (var-get current-season) }
    ))
  )
    (match rights
      rights-data (match season-usage
        usage-data (some {
          allocation: (get allocation rights-data),
          used: (get total-used usage-data),
          efficiency: (if (> (get allocation rights-data) u0)
            (/ (* (get total-used usage-data) u100) (get allocation rights-data))
            u0
          )
        })
        none
      )
      none
    )
  )
)

;; Get trade order details
(define-read-only (get-trade-order (trade-id uint))
  (map-get? trade-orders trade-id)
)

;; Get conservation status
(define-read-only (get-conservation-status)
  {
    mode: (var-get conservation-mode),
    total-allocated: (var-get total-allocated),
    current-season: (var-get current-season)
  }
)

;; Check if entity is conservation compliant
(define-read-only (is-conservation-compliant (owner principal))
  (match (get-usage-efficiency owner)
    efficiency-data (< (get efficiency efficiency-data) CONSERVATION_THRESHOLD)
    false
  )
)

;; private functions

;; Check and update conservation compliance
(define-private (check-conservation-compliance (owner principal))
  (let (
    (current-rights (unwrap! (map-get? water-rights owner) ERR_NOT_FOUND))
    (compliant (is-conservation-compliant owner))
  )
    (if (not compliant)
      (begin
        (map-set water-rights owner
          (merge current-rights { conservation-compliant: false })
        )
        (if (var-get conservation-mode)
          ERR_COMPLIANCE_VIOLATION
          (ok true)
        )
      )
      (begin
        (map-set water-rights owner
          (merge current-rights { conservation-compliant: true })
        )
        (ok true)
      )
    )
  )
)

