
;; title: digital-merchandise-store
;; version: 1.0.0
;; summary: Digital Merchandise Store for Virtual Concert Hall
;; description: Enables artists to create and sell exclusive virtual merchandise as NFTs, manages limited edition releases and auctions, handles instant delivery of digital items to attendee wallets, and tracks collectible authenticity.

;; Error codes
(define-constant ERR-UNAUTHORIZED u1)
(define-constant ERR-ALREADY-EXISTS u2)
(define-constant ERR-NOT-FOUND u3)
(define-constant ERR-SOLD-OUT u4)
(define-constant ERR-INVALID-PARAMETERS u5)
(define-constant ERR-INSUFFICIENT-FUNDS u6)
(define-constant ERR-ALREADY-OWNED u7)
(define-constant ERR-NOT-OWNER u8)
(define-constant ERR-NOT-ACTIVE u9)
(define-constant ERR-AUCTION-ENDED u10)
(define-constant ERR-BID-TOO-LOW u11)
(define-constant ERR-AUCTION-IN-PROGRESS u12)

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant PLATFORM-FEE-PERCENT u10) ;; 10% platform fee

;; Data variables
(define-data-var total-collections uint u0)
(define-data-var total-items uint u0)
(define-data-var total-sales uint u0)
(define-data-var platform-revenue uint u0)

;; Data structures
(define-map collections
  { collection-id: uint }
  {
    name: (string-ascii 100),
    artist: principal,
    description: (string-ascii 500),
    event-id: (optional uint),
    item-count: uint,
    created-at: uint,
    active: bool
  }
)

(define-map merchandise-items
  { item-id: uint }
  {
    collection-id: uint,
    name: (string-ascii 100),
    description: (string-ascii 500),
    image-uri: (string-utf8 500),
    metadata-uri: (string-utf8 500),
    total-supply: uint,
    copies-sold: uint,
    price: uint,
    is-limited-edition: bool,
    created-at: uint,
    active: bool,
    is-auction: bool,
    auction-end-block: (optional uint),
    reserve-price: (optional uint),
    highest-bid: (optional uint),
    highest-bidder: (optional principal)
  }
)

(define-map ownership
  { item-id: uint, owner: principal }
  {
    quantity: uint,
    purchase-block: uint,
    purchase-price: uint
  }
)

(define-map artist-revenue
  { artist: principal }
  {
    total-revenue: uint,
    withdrawn-amount: uint
  }
)

(define-map user-items
  { user: principal }
  { item-ids: (list 100 uint) }
)

;; Collection management functions

(define-public (create-collection (name (string-ascii 100)) (description (string-ascii 500)) (event-id (optional uint)))
  (let
    ((collection-id (var-get total-collections)))
    
    ;; Create the collection
    (map-set collections 
      { collection-id: collection-id }
      {
        name: name,
        artist: tx-sender,
        description: description,
        event-id: event-id,
        item-count: u0,
        created-at: burn-block-height,
        active: true
      }
    )
    
    ;; Increment collection counter
    (var-set total-collections (+ collection-id u1))
    
    (ok collection-id)
  )
)

(define-public (update-collection-status (collection-id uint) (active bool))
  (let
    ((collection (unwrap! (map-get? collections { collection-id: collection-id }) (err ERR-NOT-FOUND))))
    
    ;; Validate ownership
    (asserts! (is-eq tx-sender (get artist collection)) (err ERR-UNAUTHORIZED))
    
    ;; Update the collection
    (map-set collections 
      { collection-id: collection-id }
      (merge collection { active: active })
    )
    
    (ok true)
  )
)

;; Merchandise item management

(define-public (create-merchandise-item 
  (collection-id uint) 
  (name (string-ascii 100)) 
  (description (string-ascii 500))
  (image-uri (string-utf8 500))
  (metadata-uri (string-utf8 500))
  (total-supply uint)
  (price uint)
  (is-limited-edition bool)
  (is-auction bool)
  (auction-end-block (optional uint))
  (reserve-price (optional uint))
)
  (let
    (
      (collection (unwrap! (map-get? collections { collection-id: collection-id }) (err ERR-NOT-FOUND)))
      (item-id (var-get total-items))
    )
    
    ;; Validate parameters
    (asserts! (is-eq tx-sender (get artist collection)) (err ERR-UNAUTHORIZED))
    (asserts! (get active collection) (err ERR-NOT-ACTIVE))
    (asserts! (> total-supply u0) (err ERR-INVALID-PARAMETERS))
    (asserts! (> price u0) (err ERR-INVALID-PARAMETERS))
    
    ;; Validate auction parameters
    (asserts! (or (not is-auction)
                (and 
                  is-auction 
                  (is-some auction-end-block) 
                  (is-some reserve-price) 
                  (> (unwrap! auction-end-block (err ERR-INVALID-PARAMETERS)) burn-block-height)
                )
             )
             (err ERR-INVALID-PARAMETERS))
    
    ;; Create the item
    (map-set merchandise-items 
      { item-id: item-id }
      {
        collection-id: collection-id,
        name: name,
        description: description,
        image-uri: image-uri,
        metadata-uri: metadata-uri,
        total-supply: total-supply,
        copies-sold: u0,
        price: price,
        is-limited-edition: is-limited-edition,
        created-at: burn-block-height,
        active: true,
        is-auction: is-auction,
        auction-end-block: auction-end-block,
        reserve-price: reserve-price,
        highest-bid: none,
        highest-bidder: none
      }
    )
    
    ;; Update collection item count
    (map-set collections
      { collection-id: collection-id }
      (merge collection { item-count: (+ (get item-count collection) u1) })
    )
    
    ;; Increment item counter
    (var-set total-items (+ item-id u1))
    
    (ok item-id)
  )
)

(define-public (update-merchandise-status (item-id uint) (active bool))
  (let
    (
      (item (unwrap! (map-get? merchandise-items { item-id: item-id }) (err ERR-NOT-FOUND)))
      (collection (unwrap! (map-get? collections { collection-id: (get collection-id item) }) (err ERR-NOT-FOUND)))
    )
    
    ;; Validate ownership
    (asserts! (is-eq tx-sender (get artist collection)) (err ERR-UNAUTHORIZED))
    
    ;; Cannot deactivate if auction is in progress
    (asserts! (or active 
                (not (get is-auction item)) 
                (and 
                  (get is-auction item) 
                  (is-some (get auction-end-block item)) 
                  (>= burn-block-height (unwrap-panic (get auction-end-block item)))
                )
             )
             (err ERR-AUCTION-IN-PROGRESS))
    
    ;; Update the item
    (map-set merchandise-items 
      { item-id: item-id }
      (merge item { active: active })
    )
    
    (ok true)
  )
)

;; Purchase functions

(define-public (purchase-merchandise (item-id uint) (quantity uint))
  (let
    (
      (item (unwrap! (map-get? merchandise-items { item-id: item-id }) (err ERR-NOT-FOUND)))
      (collection (unwrap! (map-get? collections { collection-id: (get collection-id item) }) (err ERR-NOT-FOUND)))
      (total-price (* (get price item) quantity))
      (platform-fee (/ (* total-price PLATFORM-FEE-PERCENT) u100))
      (artist-revenue-amount (- total-price platform-fee))
      (available-supply (- (get total-supply item) (get copies-sold item)))
      (user-items-data (default-to { item-ids: (list) } (map-get? user-items { user: tx-sender })))
      (current-ownership (map-get? ownership { item-id: item-id, owner: tx-sender }))
    )
    
    ;; Validate purchase
    (asserts! (get active item) (err ERR-NOT-ACTIVE))
    (asserts! (get active collection) (err ERR-NOT-ACTIVE))
    (asserts! (not (get is-auction item)) (err ERR-INVALID-PARAMETERS)) ;; Cannot directly purchase auction items
    (asserts! (>= available-supply quantity) (err ERR-SOLD-OUT))
    
    ;; Process payment
    (unwrap! (stx-transfer? total-price tx-sender CONTRACT-OWNER) (err ERR-INSUFFICIENT-FUNDS))
    
    ;; Update ownership
    (if (is-some current-ownership)
      (map-set ownership
        { item-id: item-id, owner: tx-sender }
        {
          quantity: (+ (get quantity (unwrap-panic current-ownership)) quantity),
          purchase-block: burn-block-height,
          purchase-price: (get price item)
        }
      )
      (begin
        ;; New ownership entry
        (map-set ownership
          { item-id: item-id, owner: tx-sender }
          {
            quantity: quantity,
            purchase-block: burn-block-height,
            purchase-price: (get price item)
          }
        )
        
        ;; Update user items list only for first purchase
        (map-set user-items
          { user: tx-sender }
          { item-ids: (unwrap! (as-max-len? 
                            (append (get item-ids user-items-data) item-id) 
                            u100) 
                          (err ERR-INVALID-PARAMETERS)) }
        )
      )
    )
    
    ;; Update item data
    (map-set merchandise-items
      { item-id: item-id }
      (merge item { copies-sold: (+ (get copies-sold item) quantity) })
    )
    
    ;; Update artist revenue
    (let ((artist-data (default-to { total-revenue: u0, withdrawn-amount: u0 } (map-get? artist-revenue { artist: (get artist collection) }))))
      (map-set artist-revenue 
        { artist: (get artist collection) }
        { 
          total-revenue: (+ (get total-revenue artist-data) artist-revenue-amount),
          withdrawn-amount: (get withdrawn-amount artist-data)
        }
      )
    )
    
    ;; Update platform revenue
    (var-set platform-revenue (+ (var-get platform-revenue) platform-fee))
    
    ;; Update total sales
    (var-set total-sales (+ (var-get total-sales) u1))
    
    (ok true)
  )
)

;; Auction functions

(define-public (place-bid (item-id uint) (bid-amount uint))
  (let
    (
      (item (unwrap! (map-get? merchandise-items { item-id: item-id }) (err ERR-NOT-FOUND)))
      (collection (unwrap! (map-get? collections { collection-id: (get collection-id item) }) (err ERR-NOT-FOUND)))
      (auction-end-block (unwrap! (get auction-end-block item) (err ERR-INVALID-PARAMETERS)))
      (reserve-price (unwrap! (get reserve-price item) (err ERR-INVALID-PARAMETERS)))
      (current-highest-bid (get highest-bid item))
      (current-highest-bidder (get highest-bidder item))
    )
    
    ;; Validate bid
    (asserts! (get active item) (err ERR-NOT-ACTIVE))
    (asserts! (get active collection) (err ERR-NOT-ACTIVE))
    (asserts! (get is-auction item) (err ERR-INVALID-PARAMETERS))
    (asserts! (< burn-block-height auction-end-block) (err ERR-AUCTION-ENDED))
    (asserts! (>= bid-amount reserve-price) (err ERR-BID-TOO-LOW))
    
    ;; Check if bid is higher than current highest bid
    (asserts! (or (is-none current-highest-bid) (> bid-amount (unwrap-panic current-highest-bid))) (err ERR-BID-TOO-LOW))
    
    ;; Process bid - escrow the funds
    (unwrap! (stx-transfer? bid-amount tx-sender CONTRACT-OWNER) (err ERR-INSUFFICIENT-FUNDS))
    
    ;; Refund the previous highest bidder if any
    (if (and (is-some current-highest-bidder) (is-some current-highest-bid))
      (let
        (
          (previous-bidder (unwrap-panic current-highest-bidder))
          (previous-amount (unwrap-panic current-highest-bid))
        )
        (unwrap! (as-contract (stx-transfer? previous-amount CONTRACT-OWNER previous-bidder)) (err ERR-INSUFFICIENT-FUNDS))
      )
      true
    )
    
    ;; Update auction data
    (map-set merchandise-items
      { item-id: item-id }
      (merge item 
        {
          highest-bid: (some bid-amount),
          highest-bidder: (some tx-sender)
        }
      )
    )
    
    (ok true)
  )
)

(define-public (finalize-auction (item-id uint))
  (let
    (
      (item (unwrap! (map-get? merchandise-items { item-id: item-id }) (err ERR-NOT-FOUND)))
      (collection (unwrap! (map-get? collections { collection-id: (get collection-id item) }) (err ERR-NOT-FOUND)))
      (auction-end-block (unwrap! (get auction-end-block item) (err ERR-INVALID-PARAMETERS)))
      (highest-bid (unwrap! (get highest-bid item) (err ERR-NOT-FOUND)))
      (winner (unwrap! (get highest-bidder item) (err ERR-NOT-FOUND)))
      (platform-fee (/ (* highest-bid PLATFORM-FEE-PERCENT) u100))
      (artist-revenue-amount (- highest-bid platform-fee))
      (user-items-data (default-to { item-ids: (list) } (map-get? user-items { user: winner })))
    )
    
    ;; Validate auction status
    (asserts! (get is-auction item) (err ERR-INVALID-PARAMETERS))
    (asserts! (>= burn-block-height auction-end-block) (err ERR-AUCTION-IN-PROGRESS))
    
    ;; Update ownership
    (map-set ownership
      { item-id: item-id, owner: winner }
      {
        quantity: u1,
        purchase-block: burn-block-height,
        purchase-price: highest-bid
      }
    )
    
    ;; Update user items list
    (map-set user-items
      { user: winner }
      { item-ids: (unwrap! (as-max-len? 
                        (append (get item-ids user-items-data) item-id) 
                        u100) 
                      (err ERR-INVALID-PARAMETERS)) }
    )
    
    ;; Update item data
    (map-set merchandise-items
      { item-id: item-id }
      (merge item 
        {
          copies-sold: (+ (get copies-sold item) u1),
          active: false ;; Disable the auction item after it's been finalized
        }
      )
    )
    
    ;; Update artist revenue
    (let ((artist-data (default-to { total-revenue: u0, withdrawn-amount: u0 } (map-get? artist-revenue { artist: (get artist collection) }))))
      (map-set artist-revenue 
        { artist: (get artist collection) }
        { 
          total-revenue: (+ (get total-revenue artist-data) artist-revenue-amount),
          withdrawn-amount: (get withdrawn-amount artist-data)
        }
      )
    )
    
    ;; Update platform revenue
    (var-set platform-revenue (+ (var-get platform-revenue) platform-fee))
    
    ;; Update total sales
    (var-set total-sales (+ (var-get total-sales) u1))
    
    (ok true)
  )
)

;; Revenue withdrawal for artists

(define-public (withdraw-artist-merchandise-revenue)
  (let
    (
      (artist-data (unwrap! (map-get? artist-revenue { artist: tx-sender }) (err ERR-NOT-FOUND)))
      (available-revenue (- (get total-revenue artist-data) (get withdrawn-amount artist-data)))
    )
    
    ;; Validate available revenue
    (asserts! (> available-revenue u0) (err ERR-INSUFFICIENT-FUNDS))
    
    ;; Process payment
    (unwrap! (as-contract (stx-transfer? available-revenue CONTRACT-OWNER tx-sender)) (err ERR-INSUFFICIENT-FUNDS))
    
    ;; Update artist data
    (map-set artist-revenue
      { artist: tx-sender }
      (merge artist-data { withdrawn-amount: (get total-revenue artist-data) })
    )
    
    (ok available-revenue)
  )
)

;; Read-only functions

(define-read-only (get-collection (collection-id uint))
  (map-get? collections { collection-id: collection-id })
)

(define-read-only (get-merchandise-item (item-id uint))
  (map-get? merchandise-items { item-id: item-id })
)

(define-read-only (get-user-merchandise (user principal))
  (default-to { item-ids: (list) } (map-get? user-items { user: user }))
)

(define-read-only (get-merchandise-ownership (item-id uint) (user principal))
  (map-get? ownership { item-id: item-id, owner: user })
)

(define-read-only (get-artist-merchandise-revenue (artist principal))
  (default-to { total-revenue: u0, withdrawn-amount: u0 } (map-get? artist-revenue { artist: artist }))
)

(define-read-only (get-auction-status (item-id uint))
  (let
    ((item (map-get? merchandise-items { item-id: item-id })))
    (if (is-some item) 
      (let
        ((auction-item (unwrap-panic item)))
        (if (and (get is-auction auction-item) (is-some (get auction-end-block auction-item)))
          (some {
            is-auction: true,
            end-block: (unwrap-panic (get auction-end-block auction-item)),
            reserve-price: (unwrap-panic (get reserve-price auction-item)),
            highest-bid: (get highest-bid auction-item),
            highest-bidder: (get highest-bidder auction-item),
            is-ended: (>= burn-block-height (unwrap-panic (get auction-end-block auction-item)))
          })
          none
        )
      )
      none
    )
  )
)

