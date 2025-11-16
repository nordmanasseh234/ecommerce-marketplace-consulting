(define-constant ERR-UNAUTHORIZED (err u1))
(define-constant ERR-INVALID-LISTING (err u2))
(define-constant ERR-INVALID-AMOUNT (err u3))
(define-constant ERR-LISTING-INACTIVE (err u4))
(define-constant ERR-INSUFFICIENT-INVENTORY (err u5))
(define-constant ERR-INVALID-PLATFORM (err u6))

(define-data-var next-listing-id uint u0)
(define-data-var platform-commission-basis-points uint u200)

(define-map seller-listings
  { seller: principal, listing-id: uint }
  {
    product-name: (string-ascii 100),
    current-price: uint,
    inventory-count: uint,
    units-sold: uint,
    platform: uint,
    listing-date: uint,
    active: bool,
    performance-score: uint
  }
)

(define-map platform-assignments
  { listing-id: uint }
  {
    platform-id: uint,
    listing-url: (string-ascii 200),
    assigned-date: uint,
    optimization-tier: uint,
    ad-budget: uint
  }
)

(define-map price-history
  { listing-id: uint, history-index: uint }
  {
    price: uint,
    change-date: uint,
    reason: uint
  }
)

(define-map seller-balances
  { seller: principal }
  { revenue: uint, earnings: uint }
)

(define-public (create-listing
  (product-name (string-ascii 100))
  (initial-price uint)
  (initial-inventory uint)
  (platform uint)
)
  (begin
    (asserts! (> (string-len product-name) u0) ERR-INVALID-LISTING)
    (asserts! (> initial-price u0) ERR-INVALID-AMOUNT)
    (asserts! (> initial-inventory u0) ERR-INSUFFICIENT-INVENTORY)
    (asserts! (and (>= platform u0) (<= platform u10)) ERR-INVALID-PLATFORM)
    
    (let ((listing-id (var-get next-listing-id)))
      (map-set seller-listings
        { seller: tx-sender, listing-id: listing-id }
        {
          product-name: product-name,
          current-price: initial-price,
          inventory-count: initial-inventory,
          units-sold: u0,
          platform: platform,
          listing-date: block-height,
          active: true,
          performance-score: u50
        }
      )
      
      (map-set seller-balances
        { seller: tx-sender }
        { revenue: u0, earnings: u0 }
      )
      
      (var-set next-listing-id (+ listing-id u1))
      (ok listing-id)
    )
  )
)

(define-public (update-price
  (listing-id uint)
  (new-price uint)
  (reason uint)
)
  (begin
    (asserts! (> new-price u0) ERR-INVALID-AMOUNT)
    (let ((listing (unwrap! (map-get? seller-listings { seller: tx-sender, listing-id: listing-id }) ERR-INVALID-LISTING)))
      (asserts! (get active listing) ERR-LISTING-INACTIVE)
      
      (let ((history-index (+ (get units-sold listing) u1)))
        (map-set price-history
          { listing-id: listing-id, history-index: history-index }
          { price: new-price, change-date: block-height, reason: reason }
        )
        
        (map-set seller-listings
          { seller: tx-sender, listing-id: listing-id }
          (merge listing { current-price: new-price })
        )
        (ok true)
      )
    )
  )
)

(define-public (assign-to-platform
  (listing-id uint)
  (platform-id uint)
  (listing-url (string-ascii 200))
  (optimization-tier uint)
  (ad-budget uint)
)
  (begin
    (asserts! (> (string-len listing-url) u0) ERR-INVALID-LISTING)
    (asserts! (and (>= optimization-tier u1) (<= optimization-tier u3)) ERR-INVALID-AMOUNT)
    (let ((listing (unwrap! (map-get? seller-listings { seller: tx-sender, listing-id: listing-id }) ERR-INVALID-LISTING)))
      (asserts! (get active listing) ERR-LISTING-INACTIVE)
      
      (map-set platform-assignments
        { listing-id: listing-id }
        {
          platform-id: platform-id,
          listing-url: listing-url,
          assigned-date: block-height,
          optimization-tier: optimization-tier,
          ad-budget: ad-budget
        }
      )
      (ok true)
    )
  )
)

(define-public (record-sale
  (listing-id uint)
  (quantity-sold uint)
  (sale-amount uint)
)
  (begin
    (asserts! (> quantity-sold u0) ERR-INSUFFICIENT-INVENTORY)
    (asserts! (> sale-amount u0) ERR-INVALID-AMOUNT)
    (let ((listing (unwrap! (map-get? seller-listings { seller: tx-sender, listing-id: listing-id }) ERR-INVALID-LISTING)))
      (asserts! (>= (get inventory-count listing) quantity-sold) ERR-INSUFFICIENT-INVENTORY)
      
      (let (
        (commission (/ (* sale-amount (var-get platform-commission-basis-points)) u10000))
        (seller-earnings (- sale-amount commission))
        (current-balance (map-get? seller-balances { seller: tx-sender }))
      )
        (map-set seller-listings
          { seller: tx-sender, listing-id: listing-id }
          (merge listing {
            inventory-count: (- (get inventory-count listing) quantity-sold),
            units-sold: (+ (get units-sold listing) quantity-sold),
            performance-score: (+ (get performance-score listing) u1)
          })
        )
        
        (map-set seller-balances
          { seller: tx-sender }
          {
            revenue: (+ (get revenue (default-to { revenue: u0, earnings: u0 } current-balance)) sale-amount),
            earnings: (+ (get earnings (default-to { revenue: u0, earnings: u0 } current-balance)) seller-earnings)
          }
        )
        (ok seller-earnings)
      )
    )
  )
)

(define-read-only (get-listing (seller principal) (listing-id uint))
  (map-get? seller-listings { seller: seller, listing-id: listing-id })
)

(define-read-only (get-platform-assignment (listing-id uint))
  (map-get? platform-assignments { listing-id: listing-id })
)

(define-read-only (get-seller-balance (seller principal))
  (default-to { revenue: u0, earnings: u0 } (map-get? seller-balances { seller: seller }))
)

(define-read-only (get-price-history (listing-id uint) (history-index uint))
  (map-get? price-history { listing-id: listing-id, history-index: history-index })
)

