;; Event Ticketing Platform with Anti-Scalping and Resale Control
;; A comprehensive smart contract for managing event tickets with anti-scalping measures

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-price (err u103))
(define-constant err-event-not-active (err u104))
(define-constant err-sold-out (err u105))
(define-constant err-ticket-used (err u106))
(define-constant err-resale-not-allowed (err u107))
(define-constant err-price-too-high (err u108))
(define-constant err-cooling-period (err u109))
(define-constant err-transfer-blocked (err u110))
(define-constant err-invalid-quantity (err u111))
(define-constant err-max-tickets-exceeded (err u112))

;; Data Variables
(define-data-var next-event-id uint u1)
(define-data-var next-ticket-id uint u1)
(define-data-var platform-fee-percentage uint u250) ;; 2.5%
(define-data-var max-resale-markup uint u5000) ;; 50% markup limit
(define-data-var resale-cooling-period uint u86400) ;; 24 hours in seconds

;; Data Maps
(define-map events
  { event-id: uint }
  {
    organizer: principal,
    name: (string-ascii 100),
    venue: (string-ascii 100),
    event-date: uint,
    ticket-price: uint,
    total-tickets: uint,
    tickets-sold: uint,
    resale-allowed: bool,
    max-tickets-per-buyer: uint,
    active: bool
  }
)

(define-map tickets
  { ticket-id: uint }
  {
    event-id: uint,
    owner: principal,
    original-price: uint,
    purchase-time: uint,
    used: bool,
    resale-price: (optional uint),
    for-sale: bool,
    transfer-count: uint
  }
)

(define-map authorized-resellers
  { event-id: uint, reseller: principal }
  { authorized: bool }
)

(define-map user-ticket-count
  { event-id: uint, buyer: principal }
  { count: uint }
)

(define-map resale-history
  { ticket-id: uint, transaction-id: uint }
  {
    seller: principal,
    buyer: principal,
    price: uint,
    timestamp: uint
  }
)

(define-data-var next-transaction-id uint u1)

;; Public Functions

;; Create a new event (organizer only)
(define-public (create-event 
    (name (string-ascii 100))
    (venue (string-ascii 100))
    (event-date uint)
    (ticket-price uint)
    (total-tickets uint)
    (resale-allowed bool)
    (max-tickets-per-buyer uint)
  )
  (let 
    (
      (event-id (var-get next-event-id))
    )
    (asserts! (> ticket-price u0) err-invalid-price)
    (asserts! (> total-tickets u0) err-invalid-quantity)
    (asserts! (> max-tickets-per-buyer u0) err-invalid-quantity)
    (asserts! (>= event-date stacks-block-height) err-event-not-active)
    
    (map-set events
      { event-id: event-id }
      {
        organizer: tx-sender,
        name: name,
        venue: venue,
        event-date: event-date,
        ticket-price: ticket-price,
        total-tickets: total-tickets,
        tickets-sold: u0,
        resale-allowed: resale-allowed,
        max-tickets-per-buyer: max-tickets-per-buyer,
        active: true
      }
    )
    
    (var-set next-event-id (+ event-id u1))
    (ok event-id)
  )
)

;; Purchase tickets (anti-scalping measures included)
(define-public (purchase-tickets (event-id uint) (quantity uint))
  (let 
    (
      (event-data (unwrap! (map-get? events { event-id: event-id }) err-not-found))
      (current-user-count (default-to u0 (get count (map-get? user-ticket-count { event-id: event-id, buyer: tx-sender }))))
      (total-cost (* (get ticket-price event-data) quantity))
      (platform-fee (/ (* total-cost (var-get platform-fee-percentage)) u10000))
      (organizer-amount (- total-cost platform-fee))
    )
    ;; Validation checks
    (asserts! (get active event-data) err-event-not-active)
    (asserts! (> quantity u0) err-invalid-quantity)
    (asserts! (<= (+ (get tickets-sold event-data) quantity) (get total-tickets event-data)) err-sold-out)
    (asserts! (<= (+ current-user-count quantity) (get max-tickets-per-buyer event-data)) err-max-tickets-exceeded)
    
    ;; Create tickets - for simplicity, limit to single ticket purchase to avoid recursion
    (asserts! (is-eq quantity u1) err-invalid-quantity)
    (create-single-ticket event-id tx-sender (get ticket-price event-data))
    
    ;; Update event sold count
    (map-set events
      { event-id: event-id }
      (merge event-data { tickets-sold: (+ (get tickets-sold event-data) quantity) })
    )
    
    ;; Update user ticket count
    (map-set user-ticket-count
      { event-id: event-id, buyer: tx-sender }
      { count: (+ current-user-count quantity) }
    )
    
    ;; Transfer payment to organizer (minus platform fee)
    (try! (stx-transfer? organizer-amount tx-sender (get organizer event-data)))
    (try! (stx-transfer? platform-fee tx-sender contract-owner))
    
    (ok quantity)
  )
)

;; List ticket for resale (with anti-scalping controls)
(define-public (list-ticket-for-resale (ticket-id uint) (resale-price uint))
  (let 
    (
      (ticket-data (unwrap! (map-get? tickets { ticket-id: ticket-id }) err-not-found))
      (event-data (unwrap! (map-get? events { event-id: (get event-id ticket-data) }) err-not-found))
      (max-allowed-price (+ (get original-price ticket-data) (/ (* (get original-price ticket-data) (var-get max-resale-markup)) u10000)))
      (time-since-purchase (- stacks-block-height (get purchase-time ticket-data)))
    )
    ;; Validation checks
    (asserts! (is-eq (get owner ticket-data) tx-sender) err-unauthorized)
    (asserts! (not (get used ticket-data)) err-ticket-used)
    (asserts! (get resale-allowed event-data) err-resale-not-allowed)
    (asserts! (<= resale-price max-allowed-price) err-price-too-high)
    (asserts! (>= time-since-purchase (var-get resale-cooling-period)) err-cooling-period)
    
    ;; Update ticket for resale
    (map-set tickets
      { ticket-id: ticket-id }
      (merge ticket-data {
        resale-price: (some resale-price),
        for-sale: true
      })
    )
    
    (ok true)
  )
)

;; Purchase ticket from resale market
(define-public (purchase-resale-ticket (ticket-id uint))
  (let 
    (
      (ticket-data (unwrap! (map-get? tickets { ticket-id: ticket-id }) err-not-found))
      (resale-price (unwrap! (get resale-price ticket-data) err-not-found))
      (platform-fee (/ (* resale-price (var-get platform-fee-percentage)) u10000))
      (seller-amount (- resale-price platform-fee))
      (transaction-id (var-get next-transaction-id))
    )
    ;; Validation checks
    (asserts! (get for-sale ticket-data) err-not-found)
    (asserts! (not (get used ticket-data)) err-ticket-used)
    (asserts! (not (is-eq (get owner ticket-data) tx-sender)) err-unauthorized)
    
    ;; Record resale transaction
    (map-set resale-history
      { ticket-id: ticket-id, transaction-id: transaction-id }
      {
        seller: (get owner ticket-data),
        buyer: tx-sender,
        price: resale-price,
        timestamp: stacks-block-height
      }
    )
    
    ;; Transfer ticket ownership
    (map-set tickets
      { ticket-id: ticket-id }
      (merge ticket-data {
        owner: tx-sender,
        purchase-time: stacks-block-height,
        resale-price: none,
        for-sale: false,
        transfer-count: (+ (get transfer-count ticket-data) u1)
      })
    )
    
    ;; Transfer payment
    (try! (stx-transfer? seller-amount tx-sender (get owner ticket-data)))
    (try! (stx-transfer? platform-fee tx-sender contract-owner))
    
    (var-set next-transaction-id (+ transaction-id u1))
    (ok true)
  )
)

;; Transfer ticket to another user (fan-to-fan transfer)
(define-public (transfer-ticket (ticket-id uint) (recipient principal))
  (let 
    (
      (ticket-data (unwrap! (map-get? tickets { ticket-id: ticket-id }) err-not-found))
      (event-data (unwrap! (map-get? events { event-id: (get event-id ticket-data) }) err-not-found))
    )
    ;; Validation checks
    (asserts! (is-eq (get owner ticket-data) tx-sender) err-unauthorized)
    (asserts! (not (get used ticket-data)) err-ticket-used)
    (asserts! (< (get transfer-count ticket-data) u3) err-transfer-blocked) ;; Max 3 transfers
    (asserts! (not (is-eq tx-sender recipient)) err-unauthorized)
    
    ;; Update ticket ownership
    (map-set tickets
      { ticket-id: ticket-id }
      (merge ticket-data {
        owner: recipient,
        for-sale: false,
        resale-price: none,
        transfer-count: (+ (get transfer-count ticket-data) u1)
      })
    )
    
    (ok true)
  )
)

;; Use/validate ticket at event
(define-public (use-ticket (ticket-id uint))
  (let 
    (
      (ticket-data (unwrap! (map-get? tickets { ticket-id: ticket-id }) err-not-found))
      (event-data (unwrap! (map-get? events { event-id: (get event-id ticket-data) }) err-not-found))
    )
    ;; Only organizer or authorized validators can mark tickets as used
    (asserts! (or (is-eq tx-sender (get organizer event-data)) (is-eq tx-sender contract-owner)) err-unauthorized)
    (asserts! (not (get used ticket-data)) err-ticket-used)
    
    ;; Mark ticket as used
    (map-set tickets
      { ticket-id: ticket-id }
      (merge ticket-data { used: true })
    )
    
    (ok true)
  )
)

;; Cancel resale listing
(define-public (cancel-resale (ticket-id uint))
  (let 
    (
      (ticket-data (unwrap! (map-get? tickets { ticket-id: ticket-id }) err-not-found))
    )
    (asserts! (is-eq (get owner ticket-data) tx-sender) err-unauthorized)
    (asserts! (get for-sale ticket-data) err-not-found)
    
    (map-set tickets
      { ticket-id: ticket-id }
      (merge ticket-data {
        resale-price: none,
        for-sale: false
      })
    )
    
    (ok true)
  )
)

;; Admin function to authorize resellers
(define-public (authorize-reseller (event-id uint) (reseller principal))
  (let 
    (
      (event-data (unwrap! (map-get? events { event-id: event-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get organizer event-data)) err-unauthorized)
    
    (map-set authorized-resellers
      { event-id: event-id, reseller: reseller }
      { authorized: true }
    )
    
    (ok true)
  )
)

;; Admin function to pause/resume event
(define-public (toggle-event-status (event-id uint))
  (let 
    (
      (event-data (unwrap! (map-get? events { event-id: event-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get organizer event-data)) err-unauthorized)
    
    (map-set events
      { event-id: event-id }
      (merge event-data { active: (not (get active event-data)) })
    )
    
    (ok true)
  )
)

;; Admin function to update platform settings
(define-public (update-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee u1000) err-invalid-price) ;; Max 10%
    (var-set platform-fee-percentage new-fee)
    (ok true)
  )
)

(define-public (update-max-resale-markup (new-markup uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-markup u10000) err-invalid-price) ;; Max 100%
    (var-set max-resale-markup new-markup)
    (ok true)
  )
)

;; Private Functions

;; Helper function to create a single ticket
(define-private (create-single-ticket (event-id uint) (owner principal) (price uint))
  (let 
    (
      (ticket-id (var-get next-ticket-id))
    )
    (map-set tickets
      { ticket-id: ticket-id }
      {
        event-id: event-id,
        owner: owner,
        original-price: price,
        purchase-time: stacks-block-height,
        used: false,
        resale-price: none,
        for-sale: false,
        transfer-count: u0
      }
    )
    
    (var-set next-ticket-id (+ ticket-id u1))
    ticket-id
  )
)

;; Read-Only Functions

;; Get event details
(define-read-only (get-event (event-id uint))
  (map-get? events { event-id: event-id })
)

;; Get ticket details
(define-read-only (get-ticket (ticket-id uint))
  (map-get? tickets { ticket-id: ticket-id })
)

;; Get user's tickets for an event
(define-read-only (get-user-tickets (event-id uint) (user principal))
  (get count (default-to { count: u0 } (map-get? user-ticket-count { event-id: event-id, buyer: user })))
)

;; Check if user is authorized reseller
(define-read-only (is-authorized-reseller (event-id uint) (reseller principal))
  (default-to false (get authorized (map-get? authorized-resellers { event-id: event-id, reseller: reseller })))
)

;; Get platform settings
(define-read-only (get-platform-fee)
  (var-get platform-fee-percentage)
)

(define-read-only (get-max-resale-markup)
  (var-get max-resale-markup)
)

(define-read-only (get-resale-cooling-period)
  (var-get resale-cooling-period)
)

;; Get next available IDs
(define-read-only (get-next-event-id)
  (var-get next-event-id)
)

(define-read-only (get-next-ticket-id)
  (var-get next-ticket-id)
)

;; Check if ticket is available for purchase in resale market
(define-read-only (is-ticket-for-sale (ticket-id uint))
  (match (map-get? tickets { ticket-id: ticket-id })
    ticket-data (and (get for-sale ticket-data) (not (get used ticket-data)))
    false
  )
)

;; Get resale history for a ticket
(define-read-only (get-resale-history (ticket-id uint) (transaction-id uint))
  (map-get? resale-history { ticket-id: ticket-id, transaction-id: transaction-id })
)


