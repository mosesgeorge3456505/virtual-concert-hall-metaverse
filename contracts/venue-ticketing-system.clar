
;; title: venue-ticketing-system
;; version: 1.0.0
;; summary: Virtual Concert Hall Ticketing System
;; description: Manages ticket sales for virtual performances, controls venue capacity and seating arrangements, handles VIP access, and distributes revenue.

;; Error codes
(define-constant ERR-UNAUTHORIZED u1)
(define-constant ERR-ALREADY-LISTED u2)
(define-constant ERR-NOT-FOUND u3)
(define-constant ERR-VENUE-FULL u4)
(define-constant ERR-INVALID-PARAMETERS u5)
(define-constant ERR-INSUFFICIENT-FUNDS u6)
(define-constant ERR-TICKET-OWNED u7)
(define-constant ERR-NOT-TICKET-OWNER u8)
(define-constant ERR-EVENT-ENDED u9)
(define-constant ERR-EVENT-NOT-STARTED u10)

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant PLATFORM-FEE-PERCENT u10) ;; 10% platform fee
(define-constant MAX-VENUE-CAPACITY u1000)
(define-constant VIP-SECTION-CAPACITY u100)

;; Data variables
(define-data-var total-venues uint u0)
(define-data-var total-events uint u0)
(define-data-var total-tickets-sold uint u0)
(define-data-var platform-revenue uint u0)

;; Data structures
(define-map venues
  { venue-id: uint }
  {
    name: (string-ascii 100),
    owner: principal,
    capacity: uint,
    vip-capacity: uint,
    active: bool
  }
)

(define-map events
  { event-id: uint }
  {
    venue-id: uint,
    name: (string-ascii 100),
    artist: principal,
    start-time: uint,
    end-time: uint,
    ticket-price: uint,
    vip-ticket-price: uint,
    tickets-available: uint,
    vip-tickets-available: uint,
    tickets-sold: uint,
    vip-tickets-sold: uint,
    total-revenue: uint,
    active: bool
  }
)

(define-map tickets
  { ticket-id: (tuple (event-id uint) (ticket-number uint)) }
  {
    owner: principal,
    is-vip: bool,
    used: bool,
    price-paid: uint,
    purchase-time: uint
  }
)

(define-map user-tickets
  { user: principal }
  { ticket-ids: (list 100 (tuple (event-id uint) (ticket-number uint))) }
)

;; Revenue distribution tracking
(define-map revenue-by-artist
  { artist: principal }
  { total-revenue: uint, withdrawn-amount: uint }
)

;; VIP access control
(define-map vip-access
  { event-id: uint, user: principal }
  { access-level: uint, backstage: bool }
)

;; Venue management functions

(define-public (create-venue (name (string-ascii 100)) (capacity uint) (vip-capacity uint))
  (let
    (
      (venue-id (var-get total-venues))
      (total-capacity (+ capacity vip-capacity))
    )
    
    ;; Validate parameters
    (asserts! (<= total-capacity MAX-VENUE-CAPACITY) (err ERR-INVALID-PARAMETERS))
    (asserts! (> capacity u0) (err ERR-INVALID-PARAMETERS))
    
    ;; Store the venue
    (map-set venues 
      { venue-id: venue-id }
      {
        name: name,
        owner: tx-sender,
        capacity: capacity,
        vip-capacity: vip-capacity,
        active: true
      }
    )
    
    ;; Increment venue counter
    (var-set total-venues (+ venue-id u1))
    
    (ok venue-id)
  )
)

(define-public (update-venue (venue-id uint) (name (string-ascii 100)) (capacity uint) (vip-capacity uint) (active bool))
  (let
    (
      (venue (unwrap! (map-get? venues { venue-id: venue-id }) (err ERR-NOT-FOUND)))
      (total-capacity (+ capacity vip-capacity))
    )
    
    ;; Validate owner
    (asserts! (is-eq (get owner venue) tx-sender) (err ERR-UNAUTHORIZED))
    
    ;; Validate parameters
    (asserts! (<= total-capacity MAX-VENUE-CAPACITY) (err ERR-INVALID-PARAMETERS))
    (asserts! (> capacity u0) (err ERR-INVALID-PARAMETERS))
    
    ;; Update the venue
    (map-set venues 
      { venue-id: venue-id }
      {
        name: name,
        owner: tx-sender,
        capacity: capacity,
        vip-capacity: vip-capacity,
        active: active
      }
    )
    
    (ok true)
  )
)

;; Event management functions

(define-public (create-event 
  (venue-id uint) 
  (name (string-ascii 100)) 
  (start-time uint) 
  (end-time uint) 
  (ticket-price uint) 
  (vip-ticket-price uint))
  (let
    (
      (venue (unwrap! (map-get? venues { venue-id: venue-id }) (err ERR-NOT-FOUND)))
      (event-id (var-get total-events))
      (regular-capacity (get capacity venue))
      (vip-capacity (get vip-capacity venue))
    )
    
    ;; Validate parameters
    (asserts! (is-eq (get owner venue) tx-sender) (err ERR-UNAUTHORIZED))
    (asserts! (> end-time start-time) (err ERR-INVALID-PARAMETERS))
    (asserts! (> start-time burn-block-height) (err ERR-INVALID-PARAMETERS))
    (asserts! (> ticket-price u0) (err ERR-INVALID-PARAMETERS))
    (asserts! (>= vip-ticket-price ticket-price) (err ERR-INVALID-PARAMETERS))
    (asserts! (get active venue) (err ERR-INVALID-PARAMETERS))
    
    ;; Create the event
    (map-set events 
      { event-id: event-id }
      {
        venue-id: venue-id,
        name: name,
        artist: tx-sender,
        start-time: start-time,
        end-time: end-time,
        ticket-price: ticket-price,
        vip-ticket-price: vip-ticket-price,
        tickets-available: regular-capacity,
        vip-tickets-available: vip-capacity,
        tickets-sold: u0,
        vip-tickets-sold: u0,
        total-revenue: u0,
        active: true
      }
    )
    
    ;; Increment event counter
    (var-set total-events (+ event-id u1))
    
    (ok event-id)
  )
)

(define-public (update-event-status (event-id uint) (active bool))
  (let
    ((event (unwrap! (map-get? events { event-id: event-id }) (err ERR-NOT-FOUND))))
    
    ;; Validate owner
    (asserts! (is-eq (get artist event) tx-sender) (err ERR-UNAUTHORIZED))
    
    ;; Update the event
    (map-set events 
      { event-id: event-id }
      (merge event { active: active })
    )
    
    (ok true)
  )
)

;; Ticket purchasing

(define-public (buy-ticket (event-id uint) (is-vip bool))
  (let
    (
      (event (unwrap! (map-get? events { event-id: event-id }) (err ERR-NOT-FOUND)))
      (ticket-price (if is-vip (get vip-ticket-price event) (get ticket-price event)))
      (tickets-available (if is-vip (get vip-tickets-available event) (get tickets-available event)))
      (tickets-sold (if is-vip (get vip-tickets-sold event) (get tickets-sold event)))
      (next-ticket-number (if is-vip 
                           (+ (get vip-tickets-sold event) u1) 
                           (+ (get tickets-sold event) u1)))
      (ticket-id (tuple (event-id event-id) (ticket-number next-ticket-number)))
      (platform-fee (/ (* ticket-price PLATFORM-FEE-PERCENT) u100))
      (artist-revenue (- ticket-price platform-fee))
      (user-tickets-data (default-to { ticket-ids: (list) } 
                          (map-get? user-tickets { user: tx-sender })))
    )
    
    ;; Validate event and ticket availability
    (asserts! (get active event) (err ERR-NOT-FOUND))
    (asserts! (< burn-block-height (get end-time event)) (err ERR-EVENT-ENDED))
    (asserts! (> tickets-available u0) (err ERR-VENUE-FULL))
    
    ;; Process payment
    (unwrap! (stx-transfer? ticket-price tx-sender CONTRACT-OWNER) (err ERR-INSUFFICIENT-FUNDS))
    
    ;; Create ticket
    (map-set tickets
      { ticket-id: ticket-id }
      {
        owner: tx-sender,
        is-vip: is-vip,
        used: false,
        price-paid: ticket-price,
        purchase-time: burn-block-height
      }
    )
    
    ;; Update user tickets list
    (map-set user-tickets
      { user: tx-sender }
      { ticket-ids: (unwrap! (as-max-len? 
                            (append (get ticket-ids user-tickets-data) ticket-id) 
                            u100) 
                          (err ERR-INVALID-PARAMETERS)) }
    )
    
    ;; Update event data
    (map-set events
      { event-id: event-id }
      (merge event 
        {
          tickets-available: (if is-vip 
                            (get tickets-available event) 
                            (- tickets-available u1)),
          vip-tickets-available: (if is-vip 
                                (- tickets-available u1) 
                                (get vip-tickets-available event)),
          tickets-sold: (if is-vip 
                         (get tickets-sold event) 
                         (+ tickets-sold u1)),
          vip-tickets-sold: (if is-vip 
                             (+ tickets-sold u1) 
                             (get vip-tickets-sold event)),
          total-revenue: (+ (get total-revenue event) ticket-price)
        }
      )
    )
    
    ;; Update artist revenue
    (let ((artist-data (default-to { total-revenue: u0, withdrawn-amount: u0 } 
                         (map-get? revenue-by-artist { artist: (get artist event) }))))
      (map-set revenue-by-artist 
        { artist: (get artist event) }
        { 
          total-revenue: (+ (get total-revenue artist-data) artist-revenue),
          withdrawn-amount: (get withdrawn-amount artist-data)
        }
      )
    )
    
    ;; Update platform revenue
    (var-set platform-revenue (+ (var-get platform-revenue) platform-fee))
    
    ;; Update total tickets sold
    (var-set total-tickets-sold (+ (var-get total-tickets-sold) u1))
    
    (ok ticket-id)
  )
)

;; Ticket verification and usage

(define-public (use-ticket (ticket-id (tuple (event-id uint) (ticket-number uint))))
  (let
    (
      (ticket (unwrap! (map-get? tickets { ticket-id: ticket-id }) (err ERR-NOT-FOUND)))
      (event-id (get event-id ticket-id))
      (event (unwrap! (map-get? events { event-id: event-id }) (err ERR-NOT-FOUND)))
    )
    
    ;; Validate ticket
    (asserts! (is-eq (get owner ticket) tx-sender) (err ERR-NOT-TICKET-OWNER))
    (asserts! (not (get used ticket)) (err ERR-INVALID-PARAMETERS))
    (asserts! (>= burn-block-height (get start-time event)) (err ERR-EVENT-NOT-STARTED))
    (asserts! (<= burn-block-height (get end-time event)) (err ERR-EVENT-ENDED))
    
    ;; Mark ticket as used
    (map-set tickets
      { ticket-id: ticket-id }
      (merge ticket { used: true })
    )
    
    (ok true)
  )
)

(define-public (verify-ticket (ticket-id (tuple (event-id uint) (ticket-number uint))) (user principal))
  (let
    (
      (ticket (unwrap! (map-get? tickets { ticket-id: ticket-id }) (err ERR-NOT-FOUND)))
      (event-id (get event-id ticket-id))
      (event (unwrap! (map-get? events { event-id: event-id }) (err ERR-NOT-FOUND)))
    )
    
    ;; Only the event artist or venue owner can verify tickets
    (asserts! (or 
               (is-eq tx-sender (get artist event))
               (is-eq tx-sender (get owner (unwrap! (map-get? venues { venue-id: (get venue-id event) }) (err ERR-NOT-FOUND))))
              ) 
              (err ERR-UNAUTHORIZED))
    
    ;; Verify ticket ownership and validity
    (asserts! (is-eq (get owner ticket) user) (err ERR-NOT-TICKET-OWNER))
    (asserts! (not (get used ticket)) (err ERR-INVALID-PARAMETERS))
    (asserts! (>= burn-block-height (get start-time event)) (err ERR-EVENT-NOT-STARTED))
    (asserts! (<= burn-block-height (get end-time event)) (err ERR-EVENT-ENDED))
    
    (ok {
      is-valid: true,
      is-vip: (get is-vip ticket),
      event-name: (get name event),
      purchase-time: (get purchase-time ticket)
    })
  )
)

;; VIP access management

(define-public (grant-vip-access (event-id uint) (user principal) (access-level uint) (backstage bool))
  (let
    ((event (unwrap! (map-get? events { event-id: event-id }) (err ERR-NOT-FOUND))))
    
    ;; Only the artist can grant VIP access
    (asserts! (is-eq tx-sender (get artist event)) (err ERR-UNAUTHORIZED))
    
    ;; Set VIP access
    (map-set vip-access
      { event-id: event-id, user: user }
      { access-level: access-level, backstage: backstage }
    )
    
    (ok true)
  )
)

;; Revenue withdrawal for artists

(define-public (withdraw-artist-revenue)
  (let
    (
      (artist-data (unwrap! (map-get? revenue-by-artist { artist: tx-sender }) (err ERR-NOT-FOUND)))
      (available-revenue (- (get total-revenue artist-data) (get withdrawn-amount artist-data)))
    )
    
    ;; Validate available revenue
    (asserts! (> available-revenue u0) (err ERR-INSUFFICIENT-FUNDS))
    
    ;; Process payment
    (unwrap! (as-contract (stx-transfer? available-revenue CONTRACT-OWNER tx-sender)) (err ERR-INSUFFICIENT-FUNDS))
    
    ;; Update artist data
    (map-set revenue-by-artist
      { artist: tx-sender }
      (merge artist-data { withdrawn-amount: (get total-revenue artist-data) })
    )
    
    (ok available-revenue)
  )
)

;; Read-only functions

(define-read-only (get-venue (venue-id uint))
  (map-get? venues { venue-id: venue-id })
)

(define-read-only (get-event (event-id uint))
  (map-get? events { event-id: event-id })
)

(define-read-only (get-ticket (ticket-id (tuple (event-id uint) (ticket-number uint))))
  (map-get? tickets { ticket-id: ticket-id })
)

(define-read-only (get-user-tickets (user principal))
  (default-to { ticket-ids: (list) } (map-get? user-tickets { user: user }))
)

(define-read-only (get-artist-revenue (artist principal))
  (default-to { total-revenue: u0, withdrawn-amount: u0 } (map-get? revenue-by-artist { artist: artist }))
)

(define-read-only (get-vip-access-info (event-id uint) (user principal))
  (default-to { access-level: u0, backstage: false } (map-get? vip-access { event-id: event-id, user: user }))
)

