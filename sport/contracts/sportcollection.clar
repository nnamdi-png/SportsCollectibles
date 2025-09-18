;; Sports Collectibles Exchange
;; Marketplace for trading sports memorabilia NFTs

(define-constant EXCHANGE_ADMIN tx-sender)
(define-constant ERR_PERMISSION_DENIED (err u700))
(define-constant ERR_COLLECTIBLE_MISSING (err u701))
(define-constant ERR_DUPLICATE_ENTRY (err u702))
(define-constant ERR_FUNDS_INSUFFICIENT (err u703))
(define-constant ERR_AMOUNT_INVALID (err u704))
(define-constant ERR_SELF_TRADE_BLOCKED (err u705))
(define-constant ERR_OWNER_MISMATCH (err u706))
(define-constant ERR_INPUT_INVALID (err u707))
(define-constant ERR_EXPIRED_BID (err u708))

;; Sports collectible listings
(define-map collectible-exchange uint {
    sports-contract: principal,
    item-id: uint,
    collector: principal,
    asking-price: uint,
    is-active: bool,
    listed-block: uint
})

;; Collector bids on items
(define-map collector-bids { exchange-id: uint, bidder: principal } {
    bid-amount: uint,
    valid-until: uint,
    active-status: bool
})

;; Collector trading statistics
(define-map collector-stats principal {
    items-sold: uint,
    total-spent: uint,
    current-listings: uint
})

;; Exchange settings
(define-data-var service-fee uint u275) ;; 2.75% in basis points
(define-data-var next-exchange-id uint u1)
(define-data-var exchange-volume uint u0)

;; List sports collectible
(define-public (list-sports-item (sports-contract <sports-nft-trait>) (item-id uint) (asking-price uint))
    (let ((exchange-id (var-get next-exchange-id))
          (collector tx-sender)
          (contract-addr (contract-of sports-contract)))
        
        ;; Parameter validation
        (asserts! (> asking-price u0) ERR_AMOUNT_INVALID)
        (asserts! (<= asking-price u2500000000) ERR_AMOUNT_INVALID)
        (asserts! (<= item-id u4294967295) ERR_INPUT_INVALID)
        
        ;; Verify item ownership
        (asserts! (is-some (unwrap-panic (contract-call? sports-contract get-owner item-id))) ERR_OWNER_MISMATCH)
        
        ;; Create exchange listing
        (map-set collectible-exchange exchange-id {
            sports-contract: contract-addr,
            item-id: item-id,
            collector: collector,
            asking-price: asking-price,
            is-active: true,
            listed-block: stacks-block-height
        })
        
        ;; Update collector statistics
        (let ((collector-data (default-to { items-sold: u0, total-spent: u0, current-listings: u0 }
                                          (map-get? collector-stats collector))))
            (map-set collector-stats collector
                (merge collector-data { current-listings: (+ (get current-listings collector-data) u1) }))
        )
        
        (var-set next-exchange-id (+ exchange-id u1))
        (ok exchange-id)
    ))

;; Purchase sports collectible
(define-public (buy-sports-item (exchange-id uint))
    (let ((listing (unwrap! (map-get? collectible-exchange exchange-id) ERR_COLLECTIBLE_MISSING))
          (buyer tx-sender)
          (price (get asking-price listing))
          (seller (get collector listing))
          (fee (/ (* price (var-get service-fee)) u10000))
          (seller-payment (- price fee)))
        
        (asserts! (get is-active listing) ERR_COLLECTIBLE_MISSING)
        (asserts! (not (is-eq buyer seller)) ERR_SELF_TRADE_BLOCKED)
        
        ;; Execute transaction
        (try! (stx-transfer? seller-payment buyer seller))
        (try! (stx-transfer? fee buyer EXCHANGE_ADMIN))
        
        ;; Update listing status
        (map-set collectible-exchange exchange-id (merge listing { is-active: false }))
        
        ;; Update collector statistics
        (let ((seller-data (default-to { items-sold: u0, total-spent: u0, current-listings: u0 }
                                       (map-get? collector-stats seller)))
              (buyer-data (default-to { items-sold: u0, total-spent: u0, current-listings: u0 }
                                      (map-get? collector-stats buyer))))
            (map-set collector-stats seller
                (merge seller-data {
                    items-sold: (+ (get items-sold seller-data) u1),
                    total-spent: (+ (get total-spent seller-data) price),
                    current-listings: (- (get current-listings seller-data) u1)
                }))
            (map-set collector-stats buyer
                (merge buyer-data {
                    total-spent: (+ (get total-spent buyer-data) price)
                }))
        )
        
        (var-set exchange-volume (+ (var-get exchange-volume) price))
        (ok true)
    ))

;; Submit bid on collectible
(define-public (submit-bid (exchange-id uint) (bid-amount uint) (validity-period uint))
    (let ((listing (unwrap! (map-get? collectible-exchange exchange-id) ERR_COLLECTIBLE_MISSING))
          (bidder tx-sender))
        
        (asserts! (> bid-amount u0) ERR_AMOUNT_INVALID)
        (asserts! (<= bid-amount u2500000000) ERR_AMOUNT_INVALID)
        (asserts! (> validity-period u0) ERR_INPUT_INVALID)
        (asserts! (<= validity-period u144000) ERR_INPUT_INVALID)
        
        (let ((valid-until (+ stacks-block-height validity-period)))
            (asserts! (get is-active listing) ERR_COLLECTIBLE_MISSING)
            (asserts! (not (is-eq bidder (get collector listing))) ERR_SELF_TRADE_BLOCKED)
            
            ;; Lock bid amount
            (try! (stx-transfer? bid-amount bidder (as-contract tx-sender)))
            
            ;; Record bid
            (map-set collector-bids { exchange-id: exchange-id, bidder: bidder } {
                bid-amount: bid-amount,
                valid-until: valid-until,
                active-status: true
            })
            
            (ok true)
        )
    ))

;; Accept collector bid
(define-public (accept-collector-bid (exchange-id uint) (bidder principal))
    (let ((listing (unwrap! (map-get? collectible-exchange exchange-id) ERR_COLLECTIBLE_MISSING))
          (seller tx-sender)
          (bid-key { exchange-id: exchange-id, bidder: bidder }))
        
        (asserts! (> exchange-id u0) ERR_INPUT_INVALID)
        (asserts! (<= exchange-id (var-get next-exchange-id)) ERR_INPUT_INVALID)
        
        (let ((bid (unwrap! (map-get? collector-bids bid-key) ERR_COLLECTIBLE_MISSING))
              (amount (get bid-amount bid))
              (fee (/ (* amount (var-get service-fee)) u10000))
              (seller-payment (- amount fee)))
            
            (asserts! (is-eq seller (get collector listing)) ERR_PERMISSION_DENIED)
            (asserts! (get is-active listing) ERR_COLLECTIBLE_MISSING)
            (asserts! (get active-status bid) ERR_COLLECTIBLE_MISSING)
            (asserts! (<= stacks-block-height (get valid-until bid)) ERR_EXPIRED_BID)
            
            ;; Release from escrow
            (try! (as-contract (stx-transfer? seller-payment tx-sender seller)))
            (try! (as-contract (stx-transfer? fee tx-sender EXCHANGE_ADMIN)))
            
            ;; Update listing and bid
            (map-set collectible-exchange exchange-id (merge listing { is-active: false }))
            (map-set collector-bids bid-key (merge bid { active-status: false }))
            
            (var-set exchange-volume (+ (var-get exchange-volume) amount))
            (ok true)
        )
    ))

;; Remove collectible listing
(define-public (remove-item-listing (exchange-id uint))
    (let ((listing (unwrap! (map-get? collectible-exchange exchange-id) ERR_COLLECTIBLE_MISSING)))
        (asserts! (is-eq tx-sender (get collector listing)) ERR_PERMISSION_DENIED)
        (asserts! (get is-active listing) ERR_COLLECTIBLE_MISSING)
        
        (map-set collectible-exchange exchange-id (merge listing { is-active: false }))
        (ok true)
    ))

;; Reclaim expired bid
(define-public (reclaim_expired_bid (exchange-id uint))
    (let ((bid-key { exchange-id: exchange-id, bidder: tx-sender }))
        (asserts! (> exchange-id u0) ERR_INPUT_INVALID)
        (asserts! (<= exchange-id (var-get next-exchange-id)) ERR_INPUT_INVALID)
        
        (let ((bid (unwrap! (map-get? collector-bids bid-key) ERR_COLLECTIBLE_MISSING)))
            (asserts! (get active-status bid) ERR_COLLECTIBLE_MISSING)
            (asserts! (> stacks-block-height (get valid-until bid)) ERR_PERMISSION_DENIED)
            
            (try! (as-contract (stx-transfer? (get bid-amount bid) tx-sender tx-sender)))
            (map-set collector-bids bid-key (merge bid { active-status: false }))
            (ok (get bid-amount bid))
        )
    ))

;; Update service fee (admin only)
(define-public (set-service-fee (new-fee uint))
    (begin
        (asserts! (is-eq tx-sender EXCHANGE_ADMIN) ERR_PERMISSION_DENIED)
        (asserts! (<= new-fee u1000) ERR_AMOUNT_INVALID)
        (var-set service-fee new-fee)
        (ok new-fee)
    ))

;; Read-only functions
(define-read-only (get-collectible-listing (exchange-id uint))
    (map-get? collectible-exchange exchange-id))

(define-read-only (get-collector-bid (exchange-id uint) (bidder principal))
    (map-get? collector-bids { exchange-id: exchange-id, bidder: bidder }))

(define-read-only (get-collector-statistics (collector principal))
    (map-get? collector-stats collector))

(define-read-only (get-service-fee)
    (var-get service-fee))

(define-read-only (get-exchange-volume)
    (var-get exchange-volume))

(define-read-only (calculate-service-fees (price uint))
    (let ((fee (/ (* price (var-get service-fee)) u10000)))
        {
            service-fee: fee,
            seller-payment: (- price fee)
        }
    ))

;; Sports NFT trait definition
(define-trait sports-nft-trait
    (
        (get-owner (uint) (response (optional principal) uint))
        (transfer (uint principal principal) (response bool uint))
    ))
