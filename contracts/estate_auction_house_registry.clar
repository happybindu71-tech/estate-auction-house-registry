;; title: estate_auction_house_registry
;; version: 1.0.0
;; summary: Smart contract for Estate Auction House Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-PRICE u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-AUCTION-CLOSED u423)

(define-data-var auction-counter uint u0)
(define-data-var total-revenue uint u0)

(define-map auctions
  { auction-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 500),
    auctioneer: principal,
    starting-price: uint,
    current-bid: uint,
    highest-bidder: principal,
    created-at: uint,
    end-block: uint,
    is-active: bool,
    item-condition: (string-ascii 50)
  }
)

(define-map auction-history
  { auction-id: uint, bid-index: uint }
  {
    bidder: principal,
    amount: uint,
    bid-time: uint
  }
)

(define-map auctioneer-profile
  { auctioneer: principal }
  {
    total-auctions: uint,
    completed-auctions: uint,
    total-sales: uint,
    reputation-score: uint,
    registered-at: uint
  }
)

(define-read-only (get-auction (auction-id uint))
  (map-get? auctions { auction-id: auction-id })
)

(define-read-only (get-auctioneer-stats (auctioneer principal))
  (map-get? auctioneer-profile { auctioneer: auctioneer })
)

(define-read-only (get-highest-bid (auction-id uint))
  (match (map-get? auctions { auction-id: auction-id })
    auction (ok (get current-bid auction))
    (err ERR-NOT-FOUND)
  )
)

(define-public (register-auctioneer)
  (let ((existing (map-get? auctioneer-profile { auctioneer: tx-sender })))
    (if (is-some existing)
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set auctioneer-profile
          { auctioneer: tx-sender }
          {
            total-auctions: u0,
            completed-auctions: u0,
            total-sales: u0,
            reputation-score: u100,
            registered-at: burn-block-height
          }
        )
        (ok true)
      )
    )
  )
)

(define-public (create-auction
  (title (string-ascii 100))
  (description (string-ascii 500))
  (starting-price uint)
  (duration uint)
  (item-condition (string-ascii 50))
)
  (match (map-get? auctioneer-profile { auctioneer: tx-sender })
    profile
    (if (> starting-price u0)
      (let ((new-id (+ (var-get auction-counter) u1)))
        (map-set auctions
          { auction-id: new-id }
          {
            title: title,
            description: description,
            auctioneer: tx-sender,
            starting-price: starting-price,
            current-bid: starting-price,
            highest-bidder: tx-sender,
            created-at: burn-block-height,
            end-block: (+ burn-block-height duration),
            is-active: true,
            item-condition: item-condition
          }
        )
        (var-set auction-counter new-id)
        (ok new-id)
      )
      (err ERR-INVALID-PRICE)
    )
    (err ERR-UNAUTHORIZED)
  )
)

(define-public (place-bid (auction-id uint) (bid-amount uint))
  (match (map-get? auctions { auction-id: auction-id })
    auction
    (if (not (get is-active auction))
      (err ERR-AUCTION-CLOSED)
      (if (> bid-amount (get current-bid auction))
        (let ((bid-index (+ (get current-bid auction) u1)))
          (map-set auction-history
            { auction-id: auction-id, bid-index: bid-index }
            {
              bidder: tx-sender,
              amount: bid-amount,
              bid-time: burn-block-height
            }
          )
          (map-set auctions
            { auction-id: auction-id }
            (merge auction
              {
                current-bid: bid-amount,
                highest-bidder: tx-sender
              }
            )
          )
          (ok true)
        )
        (err ERR-INVALID-PRICE)
      )
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (close-auction (auction-id uint))
  (match (map-get? auctions { auction-id: auction-id })
    auction
    (if (is-eq (get auctioneer auction) tx-sender)
      (begin
        (map-set auctions
          { auction-id: auction-id }
          (merge auction { is-active: false })
        )
        (var-set total-revenue (+ (var-get total-revenue) (get current-bid auction)))
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)
