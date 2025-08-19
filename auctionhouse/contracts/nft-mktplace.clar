;; ========================================
;; NFT Auction System Contract
;; Complete bidding system with automatic settlement
;; ========================================

;; Define the auction NFT
(define-non-fungible-token auction-nft uint)

;; Data variables
(define-data-var nft-counter uint u0)
(define-data-var auction-id-counter uint u0)
(define-data-var contract-owner principal tx-sender)
(define-data-var platform-fee uint u250) ;; 2.5% platform fee
(define-data-var min-bid-increment uint u100000) ;; 0.1 STX minimum increment
(define-data-var auction-extension-blocks uint u144) ;; Extend auction by ~24 hours if bid in last hour

;; NFT metadata
(define-map nft-metadata
  { token-id: uint }
  {
    name: (string-ascii 64),
    description: (string-ascii 256),
    image-url: (string-ascii 256),
    creator: principal,
    created-at: uint,
    category: (string-ascii 32),
    rarity: uint,
    attributes: (string-ascii 512)
  }
)

;; Active auctions
(define-map active-auctions
  { auction-id: uint }
  {
    token-id: uint,
    seller: principal,
    starting-price: uint,
    reserve-price: uint, ;; Minimum price for sale
    current-bid: uint,
    highest-bidder: (optional principal),
    start-block: uint,
    end-block: uint,
    bid-count: uint,
    is-active: bool,
    auction-type: (string-ascii 16), ;; "english", "dutch", "sealed"
    buyout-price: (optional uint) ;; Instant buy price
  }
)

;; Bid history and tracking
(define-map bid-history
  { auction-id: uint, bid-id: uint }
  {
    bidder: principal,
    amount: uint,
    timestamp: uint,
    is-outbid: bool,
    gas-refunded: bool
  }
)

(define-data-var bid-counter uint u0)

;; Refund system for outbid amounts
(define-map pending-refunds
  { bidder: principal, auction-id: uint }
  { amount: uint }
)

;; Dutch auction specific data
(define-map dutch-auctions
  { auction-id: uint }
  {
    starting-price: uint,
    ending-price: uint,
    price-drop-per-block: uint,
    current-price: uint,
    last-price-update: uint
  }
)

;; Sealed bid auction data
(define-map sealed-bids
  { auction-id: uint, bidder: principal }
  {
    commitment: (buff 32), ;; Hash of bid amount + nonce
    reveal-amount: (optional uint),
    reveal-nonce: (optional uint),
    is-revealed: bool,
    deposited-amount: uint
  }
)

;; Auction settlements
(define-map auction-settlements
  { auction-id: uint }
  {
    final-price: uint,
    winner: principal,
    settled-at: uint,
    platform-fee-paid: uint,
    seller-received: uint,
    settlement-gas: uint
  }
)

;; User statistics
(define-map user-auction-stats
  { user: principal }
  {
    auctions-created: uint,
    auctions-won: uint,
    total-bid: uint,
    total-spent: uint,
    total-earned: uint,
    successful-sales: uint
  }
)

;; Auction analytics
(define-map auction-analytics
  { token-id: uint }
  {
    total-auctions: uint,
    highest-sale: uint,
    lowest-sale: uint,
    average-sale: uint,
    total-volume: uint,
    last-sale-price: uint,
    last-sale-date: uint
  }
)

;; Watch list for users
(define-map auction-watchlist
  { user: principal, auction-id: uint }
  {
    added-at: uint,
    notifications-enabled: bool,
    max-bid-alert: uint
  }
)

;; Constants
(define-constant ERR-NOT-AUTHORIZED (err u401))
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-AUCTION-ENDED (err u400))
(define-constant ERR-AUCTION-NOT-STARTED (err u405))
(define-constant ERR-BID-TOO-LOW (err u402))
(define-constant ERR-INVALID-AUCTION-TYPE (err u406))
(define-constant ERR-AUCTION-ACTIVE (err u403))
(define-constant ERR-RESERVE-NOT-MET (err u407))
(define-constant ERR-ALREADY-SETTLED (err u408))
(define-constant ERR-SEALED-BID-PERIOD-ACTIVE (err u409))
(define-constant ERR-INVALID-REVEAL (err u410))

;; Administrative functions
(define-public (set-platform-parameters (fee uint) (min-increment uint) (extension-blocks uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (asserts! (<= fee u1000) ERR-BID-TOO-LOW) ;; Max 10% fee
    
    (var-set platform-fee fee)
    (var-set min-bid-increment min-increment)
    (var-set auction-extension-blocks extension-blocks)
    (ok true)
  )
)

;; Mint NFT for auction
(define-public (mint-auction-nft 
    (recipient principal) 
    (name (string-ascii 64)) 
    (description (string-ascii 256)) 
    (image-url (string-ascii 256))
    (category (string-ascii 32))
    (rarity uint)
    (attributes (string-ascii 512)))
  (let ((token-id (+ (var-get nft-counter) u1)))
    (try! (nft-mint? auction-nft token-id recipient))
    
    (map-set nft-metadata
      { token-id: token-id }
      {
        name: name,
        description: description,
        image-url: image-url,
        creator: tx-sender,
        created-at: block-height,
        category: category,
        rarity: rarity,
        attributes: attributes
      }
    )
    
    ;; Initialize analytics
    (map-set auction-analytics
      { token-id: token-id }
      {
        total-auctions: u0,
        highest-sale: u0,
        lowest-sale: u0,
        average-sale: u0,
        total-volume: u0,
        last-sale-price: u0,
        last-sale-date: u0
      }
    )
    
    (var-set nft-counter token-id)
    (ok token-id)
  )
)

;; Start English auction
(define-public (start-english-auction 
    (token-id uint) 
    (starting-price uint) 
    (reserve-price uint)
    (duration-blocks uint)
    (buyout-price (optional uint)))
  (let (
    (auction-id (+ (var-get auction-id-counter) u1))
    (owner (unwrap! (nft-get-owner? auction-nft token-id) ERR-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender owner) ERR-NOT-AUTHORIZED)
    (asserts! (> starting-price u0) ERR-BID-TOO-LOW)
    (asserts! (>= reserve-price starting-price) ERR-BID-TOO-LOW)
    (asserts! (> duration-blocks u0) ERR-BID-TOO-LOW)
    
    ;; Transfer NFT to contract escrow
    (try! (nft-transfer? auction-nft token-id tx-sender (as-contract tx-sender)))
    
    (map-set active-auctions
      { auction-id: auction-id }
      {
        token-id: token-id,
        seller: tx-sender,
        starting-price: starting-price,
        reserve-price: reserve-price,
        current-bid: starting-price,
        highest-bidder: none,
        start-block: block-height,
        end-block: (+ block-height duration-blocks),
        bid-count: u0,
        is-active: true,
        auction-type: "english",
        buyout-price: buyout-price
      }
    )
    
    ;; Update user stats
    (update-user-stats tx-sender u1 u0 u0 u0 u0 u0)
    
    (var-set auction-id-counter auction-id)
    (ok auction-id)
  )
)

;; Start Dutch auction
(define-public (start-dutch-auction 
    (token-id uint) 
    (starting-price uint) 
    (ending-price uint)
    (duration-blocks uint))
  (let (
    (auction-id (+ (var-get auction-id-counter) u1))
    (owner (unwrap! (nft-get-owner? auction-nft token-id) ERR-NOT-FOUND))
    (price-drop (/ (- starting-price ending-price) duration-blocks))
  )
    (asserts! (is-eq tx-sender owner) ERR-NOT-AUTHORIZED)
    (asserts! (> starting-price ending-price) ERR-BID-TOO-LOW)
    (asserts! (> duration-blocks u0) ERR-BID-TOO-LOW)
    
    ;; Transfer NFT to contract escrow
    (try! (nft-transfer? auction-nft token-id tx-sender (as-contract tx-sender)))
    
    (map-set active-auctions
      { auction-id: auction-id }
      {
        token-id: token-id,
        seller: tx-sender,
        starting-price: starting-price,
        reserve-price: ending-price,
        current-bid: starting-price,
        highest-bidder: none,
        start-block: block-height,
        end-block: (+ block-height duration-blocks),
        bid-count: u0,
        is-active: true,
        auction-type: "dutch",
        buyout-price: none
      }
    )
    
    (map-set dutch-auctions
      { auction-id: auction-id }
      {
        starting-price: starting-price,
        ending-price: ending-price,
        price-drop-per-block: price-drop,
        current-price: starting-price,
        last-price-update: block-height
      }
    )
    
    (var-set auction-id-counter auction-id)
    (ok auction-id)
  )
)

;; Place bid on English auction
(define-public (place-bid (auction-id uint) (bid-amount uint))
  (let (
    (auction (unwrap! (map-get? active-auctions { auction-id: auction-id }) ERR-NOT-FOUND))
    (current-high-bid (get current-bid auction))
    (current-high-bidder (get highest-bidder auction))
    (bid-id (+ (var-get bid-counter) u1))
    (min-bid (+ current-high-bid (var-get min-bid-increment)))
    (time-remaining (- (get end-block auction) block-height))
  )
    (asserts! (get is-active auction) ERR-AUCTION-ENDED)
    (asserts! (is-eq (get auction-type auction) "english") ERR-INVALID-AUCTION-TYPE)
    (asserts! (<= block-height (get end-block auction)) ERR-AUCTION-ENDED)
    (asserts! (>= block-height (get start-block auction)) ERR-AUCTION-NOT-STARTED)
    (asserts! (>= bid-amount min-bid) ERR-BID-TOO-LOW)
    
    ;; Check for buyout
    (match (get buyout-price auction)
      buyout (if (>= bid-amount buyout)
        (try! (execute-buyout auction-id bid-amount))
        true
      )
      true
    )
    
    ;; Refund previous highest bidder
    (match current-high-bidder
      previous-bidder (map-set pending-refunds 
        { bidder: previous-bidder, auction-id: auction-id }
        { amount: current-high-bid }
      )
      true
    )
    
    ;; Record bid
    (map-set bid-history
      { auction-id: auction-id, bid-id: bid-id }
      {
        bidder: tx-sender,
        amount: bid-amount,
        timestamp: block-height,
        is-outbid: false,
        gas-refunded: false
      }
    )
    
    ;; Update auction with potential extension
    (let (
      (extended-end (if (< time-remaining u144)
        (+ (get end-block auction) (var-get auction-extension-blocks))
        (get end-block auction)
      ))
    )
      (map-set active-auctions
        { auction-id: auction-id }
        (merge auction {
          current-bid: bid-amount,
          highest-bidder: (some tx-sender),
          bid-count: (+ (get bid-count auction) u1),
          end-block: extended-end
        })
      )
    )
    
    ;; Mark previous bid as outbid
    (match current-high-bidder
      previous-bidder (update-bid-status auction-id previous-bidder true)
      true
    )
    
    ;; Update user stats
    (update-user-stats tx-sender u0 u0 bid-amount u0 u0 u0)
    
    (var-set bid-counter bid-id)
    (ok bid-id)
  )
)

;; Buy immediately at Dutch auction current price
(define-public (buy-dutch-auction (auction-id uint))
  (let (
    (auction (unwrap! (map-get? active-auctions { auction-id: auction-id }) ERR-NOT-FOUND))
    (current-price (get-dutch-current-price auction-id))
  )
    (asserts! (get is-active auction) ERR-AUCTION-ENDED)
    (asserts! (is-eq (get auction-type auction) "dutch") ERR-INVALID-AUCTION-TYPE)
    (asserts! (<= block-height (get end-block auction)) ERR-AUCTION-ENDED)
    (asserts! (>= block-height (get start-block auction)) ERR-AUCTION-NOT-STARTED)
    
    ;; Execute purchase at current price
    (try! (settle-auction-internal auction-id current-price tx-sender))
    
    (ok current-price)
  )
)

;; Get current price for Dutch auction
(define-read-only (get-dutch-current-price (auction-id uint))
  (match (map-get? active-auctions { auction-id: auction-id })
    auction (match (map-get? dutch-auctions { auction-id: auction-id })
      dutch-data (let (
        (blocks-elapsed (- block-height (get start-block auction)))
        (price-reduction (* blocks-elapsed (get price-drop-per-block dutch-data)))
        (current-price (if (> price-reduction (get starting-price dutch-data))
          (get ending-price dutch-data)
          (- (get starting-price dutch-data) price-reduction)
        ))
      )
        (if (> current-price (get ending-price dutch-data))
          current-price
          (get ending-price dutch-data))
      )
      u0 ;; Return 0 if dutch auction data not found
    )
    u0 ;; Return 0 if auction not found
  )
)

;; Execute buyout
(define-private (execute-buyout (auction-id uint) (buyout-amount uint))
  (begin
    (try! (settle-auction-internal auction-id buyout-amount tx-sender))
    (ok true)
  )
)

;; Settle auction
(define-public (settle-auction (auction-id uint))
  (let ((auction (unwrap! (map-get? active-auctions { auction-id: auction-id }) ERR-NOT-FOUND)))
    (asserts! (get is-active auction) ERR-ALREADY-SETTLED)
    (asserts! (> block-height (get end-block auction)) ERR-AUCTION-ACTIVE)
    
    (match (get highest-bidder auction)
      winner (begin
        (asserts! (>= (get current-bid auction) (get reserve-price auction)) ERR-RESERVE-NOT-MET)
        (try! (settle-auction-internal auction-id (get current-bid auction) winner))
        (ok true)
      )
      ;; No bids - return NFT to seller
      (begin
        (try! (as-contract (nft-transfer? auction-nft (get token-id auction) tx-sender (get seller auction))))
        (map-set active-auctions
          { auction-id: auction-id }
          (merge auction { is-active: false })
        )
        (ok false)
      )
    )
  )
)

;; Internal auction settlement logic
(define-private (settle-auction-internal (auction-id uint) (final-price uint) (winner principal))
  (let (
    (auction (unwrap! (map-get? active-auctions { auction-id: auction-id }) ERR-NOT-FOUND))
    (seller (get seller auction))
    (token-id (get token-id auction))
    (platform-fee-amount (/ (* final-price (var-get platform-fee)) u10000))
    (seller-amount (- final-price platform-fee-amount))
  )
    ;; Transfer payments
    (try! (stx-transfer? platform-fee-amount winner (var-get contract-owner)))
    (try! (stx-transfer? seller-amount winner seller))
    
    ;; Transfer NFT to winner
    (try! (as-contract (nft-transfer? auction-nft token-id tx-sender winner)))
    
    ;; Record settlement
    (map-set auction-settlements
      { auction-id: auction-id }
      {
        final-price: final-price,
        winner: winner,
        settled-at: block-height,
        platform-fee-paid: platform-fee-amount,
        seller-received: seller-amount,
        settlement-gas: u0
      }
    )
    
    ;; Update auction status
    (map-set active-auctions
      { auction-id: auction-id }
      (merge auction { 
        is-active: false,
        current-bid: final-price 
      })
    )
    
    ;; Update analytics
    (update-auction-analytics token-id final-price)
    
    ;; Update user stats
    (update-user-stats winner u0 u1 u0 final-price u0 u0)
    (update-user-stats seller u0 u0 u0 u0 seller-amount u1)
    
    (ok true)
  )
)

;; Claim refund for outbid amount
(define-public (claim-refund (auction-id uint))
  (let (
    (refund-data (unwrap! (map-get? pending-refunds { bidder: tx-sender, auction-id: auction-id }) ERR-NOT-FOUND))
    (refund-amount (get amount refund-data))
  )
    (asserts! (> refund-amount u0) ERR-NOT-FOUND)
    
    ;; Transfer refund
    (try! (as-contract (stx-transfer? refund-amount tx-sender tx-sender)))
    
    ;; Remove refund record
    (map-delete pending-refunds { bidder: tx-sender, auction-id: auction-id })
    
    (ok refund-amount)
  )
)

;; Add auction to watchlist
(define-public (add-to-watchlist (auction-id uint) (max-bid-alert uint))
  (begin
    (asserts! (is-some (map-get? active-auctions { auction-id: auction-id })) ERR-NOT-FOUND)
    
    (map-set auction-watchlist
      { user: tx-sender, auction-id: auction-id }
      {
        added-at: block-height,
        notifications-enabled: true,
        max-bid-alert: max-bid-alert
      }
    )
    (ok true)
  )
)

;; Cancel auction (only if no bids)
(define-public (cancel-auction (auction-id uint))
  (let ((auction (unwrap! (map-get? active-auctions { auction-id: auction-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get seller auction)) ERR-NOT-AUTHORIZED)
    (asserts! (get is-active auction) ERR-ALREADY-SETTLED)
    (asserts! (is-eq (get bid-count auction) u0) ERR-AUCTION-ACTIVE)
    
    ;; Return NFT to seller
    (try! (as-contract (nft-transfer? auction-nft (get token-id auction) tx-sender (get seller auction))))
    
    ;; Mark auction as inactive
    (map-set active-auctions
      { auction-id: auction-id }
      (merge auction { is-active: false })
    )
    
    (ok true)
  )
)

;; Helper functions
(define-private (update-bid-status (auction-id uint) (bidder principal) (is-outbid bool))
  true
)

(define-private (update-user-stats (user principal) (created uint) (won uint) (bid uint) (spent uint) (earned uint) (sales uint))
  (let (
    (current-stats (default-to 
      { auctions-created: u0, auctions-won: u0, total-bid: u0, total-spent: u0, total-earned: u0, successful-sales: u0 }
      (map-get? user-auction-stats { user: user })
    ))
  )
    (map-set user-auction-stats
      { user: user }
      {
        auctions-created: (+ (get auctions-created current-stats) created),
        auctions-won: (+ (get auctions-won current-stats) won),
        total-bid: (+ (get total-bid current-stats) bid),
        total-spent: (+ (get total-spent current-stats) spent),
        total-earned: (+ (get total-earned current-stats) earned),
        successful-sales: (+ (get successful-sales current-stats) sales)
      }
    )
    true
  )
)

(define-private (update-auction-analytics (token-id uint) (sale-price uint))
  (match (map-get? auction-analytics { token-id: token-id })
    current-analytics (let (
      (total-auctions (+ (get total-auctions current-analytics) u1))
      (total-volume (+ (get total-volume current-analytics) sale-price))
      (new-highest (if (> sale-price (get highest-sale current-analytics)) 
        sale-price 
        (get highest-sale current-analytics)))
      (new-lowest (if (is-eq (get lowest-sale current-analytics) u0) 
        sale-price 
        (if (< sale-price (get lowest-sale current-analytics))
          sale-price
          (get lowest-sale current-analytics))))
      (new-average (/ total-volume total-auctions))
    )
      (map-set auction-analytics
        { token-id: token-id }
        {
          total-auctions: total-auctions,
          highest-sale: new-highest,
          lowest-sale: new-lowest,
          average-sale: new-average,
          total-volume: total-volume,
          last-sale-price: sale-price,
          last-sale-date: block-height
        }
      )
      true
    )
    ;; If analytics don't exist, just return true (shouldn't happen in normal flow)
    true
  )
)

;; Read-only functions
(define-read-only (get-auction (auction-id uint))
  (map-get? active-auctions { auction-id: auction-id })
)

(define-read-only (get-nft-metadata (token-id uint))
  (map-get? nft-metadata { token-id: token-id })
)

(define-read-only (get-bid-history (auction-id uint) (bid-id uint))
  (map-get? bid-history { auction-id: auction-id, bid-id: bid-id })
)

(define-read-only (get-pending-refund (bidder principal) (auction-id uint))
  (map-get? pending-refunds { bidder: bidder, auction-id: auction-id })
)

(define-read-only (get-dutch-auction-data (auction-id uint))
  (map-get? dutch-auctions { auction-id: auction-id })
)

(define-read-only (get-auction-settlement (auction-id uint))
  (map-get? auction-settlements { auction-id: auction-id })
)

(define-read-only (get-user-stats (user principal))
  (map-get? user-auction-stats { user: user })
)

(define-read-only (get-auction-analytics (token-id uint))
  (map-get? auction-analytics { token-id: token-id })
)

(define-read-only (get-watchlist-item (user principal) (auction-id uint))
  (map-get? auction-watchlist { user: user, auction-id: auction-id })
)

(define-read-only (is-auction-active (auction-id uint))
  (match (map-get? active-auctions { auction-id: auction-id })
    auction (and 
      (get is-active auction)
      (<= block-height (get end-block auction))
      (>= block-height (get start-block auction))
    )
    false
  )
)

(define-read-only (get-platform-info)
  {
    total-nfts: (var-get nft-counter),
    total-auctions: (var-get auction-id-counter),
    platform-fee: (var-get platform-fee),
    min-bid-increment: (var-get min-bid-increment),
    extension-blocks: (var-get auction-extension-blocks),
    owner: (var-get contract-owner)
  }
)