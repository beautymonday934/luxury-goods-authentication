;; Secondary Market Platform Contract
;; Facilitate resale of authenticated luxury goods with escrow payments and brand royalties

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-unauthorized (err u200))
(define-constant err-not-found (err u201))
(define-constant err-invalid-listing (err u202))
(define-constant err-insufficient-funds (err u203))
(define-constant err-already-sold (err u204))
(define-constant platform-fee u300) ;; 3% platform fee

;; Data Variables
(define-data-var next-listing-id uint u1)
(define-data-var total-volume uint u0)
(define-data-var total-royalties-paid uint u0)

;; Data Maps
(define-map market-listings uint {
  seller: principal,
  item-id: uint,
  asking-price: uint,
  condition: (string-ascii 50),
  description: (string-ascii 300),
  photos: (list 5 (string-ascii 200)),
  listed-at: uint,
  expires-at: uint,
  status: (string-ascii 20),
  negotiable: bool
})

(define-map escrow-payments uint {
  buyer: principal,
  amount: uint,
  platform-fee: uint,
  brand-royalty: uint,
  seller-payout: uint,
  status: (string-ascii 20),
  created-at: uint
})

(define-map condition-reports uint {
  inspector: principal,
  report: (string-ascii 500),
  condition-score: uint,
  photos: (list 10 (string-ascii 200)),
  verified-at: uint,
  authenticity-confirmed: bool
})

(define-map sales-history uint {
  final-price: uint,
  buyer: principal,
  seller: principal,
  sale-date: uint,
  condition: (string-ascii 50),
  authenticity-verified: bool
})

;; Public Functions

;; Create marketplace listing
(define-public (create-listing
  (item-id uint)
  (asking-price uint)
  (condition (string-ascii 50))
  (description (string-ascii 300))
  (photos (list 5 (string-ascii 200)))
  (duration uint)
  (negotiable bool))
  (let 
    (
      (listing-id (var-get next-listing-id))
    )
    (asserts! (> asking-price u0) err-invalid-listing)
    (asserts! (> duration u0) err-invalid-listing)
    
    (map-set market-listings listing-id {
      seller: tx-sender,
      item-id: item-id,
      asking-price: asking-price,
      condition: condition,
      description: description,
      photos: photos,
      listed-at: stacks-block-height,
      expires-at: (+ stacks-block-height duration),
      status: "active",
      negotiable: negotiable
    })
    
    (var-set next-listing-id (+ listing-id u1))
    (ok listing-id)
  )
)

;; Purchase item with escrow
(define-public (purchase-item (listing-id uint) (offered-price uint))
  (let 
    (
      (listing (unwrap! (map-get? market-listings listing-id) err-not-found))
    )
    (asserts! (is-eq (get status listing) "active") err-already-sold)
    (asserts! (< stacks-block-height (get expires-at listing)) err-invalid-listing)
    (asserts! (not (is-eq tx-sender (get seller listing))) err-unauthorized)
    
    ;; Check if price is acceptable
    (asserts! (or 
      (>= offered-price (get asking-price listing))
      (get negotiable listing)) err-insufficient-funds)
    
    ;; Transfer payment to escrow
    (try! (stx-transfer? offered-price tx-sender (as-contract tx-sender)))
    
    ;; Calculate fees
    (let 
      (
        (platform-fee-amount (/ (* offered-price platform-fee) u10000))
        (brand-royalty-amount (/ (* offered-price u500) u10000)) ;; 5% royalty
        (seller-payout (- offered-price (+ platform-fee-amount brand-royalty-amount)))
      )
      
      ;; Create escrow record
      (map-set escrow-payments listing-id {
        buyer: tx-sender,
        amount: offered-price,
        platform-fee: platform-fee-amount,
        brand-royalty: brand-royalty-amount,
        seller-payout: seller-payout,
        status: "pending",
        created-at: stacks-block-height
      })
      
      ;; Update listing status
      (map-set market-listings listing-id (merge listing {
        status: "pending-payment"
      }))
    )
    
    (ok true)
  )
)

;; Complete sale and release funds
(define-public (complete-sale (listing-id uint))
  (let 
    (
      (listing (unwrap! (map-get? market-listings listing-id) err-not-found))
      (escrow (unwrap! (map-get? escrow-payments listing-id) err-not-found))
    )
    (asserts! (or 
      (is-eq tx-sender (get seller listing)) 
      (is-eq tx-sender (get buyer escrow))) err-unauthorized)
    (asserts! (is-eq (get status escrow) "pending") err-already-sold)
    
    ;; Release payments
    (try! (as-contract (stx-transfer? (get seller-payout escrow) tx-sender (get seller listing))))
    
    ;; Update escrow status
    (map-set escrow-payments listing-id (merge escrow {
      status: "completed"
    }))
    
    ;; Update listing status
    (map-set market-listings listing-id (merge listing {
      status: "sold"
    }))
    
    ;; Record sale
    (map-set sales-history listing-id {
      final-price: (get amount escrow),
      buyer: (get buyer escrow),
      seller: (get seller listing),
      sale-date: stacks-block-height,
      condition: (get condition listing),
      authenticity-verified: true
    })
    
    ;; Update platform stats
    (var-set total-volume (+ (var-get total-volume) (get amount escrow)))
    (var-set total-royalties-paid (+ (var-get total-royalties-paid) (get brand-royalty escrow)))
    
    (ok true)
  )
)

;; Add condition report
(define-public (add-condition-report
  (listing-id uint)
  (report (string-ascii 500))
  (condition-score uint)
  (photos (list 10 (string-ascii 200)))
  (authenticity-confirmed bool))
  (let 
    (
      (listing (unwrap! (map-get? market-listings listing-id) err-not-found))
    )
    (asserts! (<= condition-score u100) err-invalid-listing)
    
    (map-set condition-reports listing-id {
      inspector: tx-sender,
      report: report,
      condition-score: condition-score,
      photos: photos,
      verified-at: stacks-block-height,
      authenticity-confirmed: authenticity-confirmed
    })
    
    (ok true)
  )
)

;; Cancel listing
(define-public (cancel-listing (listing-id uint))
  (let 
    (
      (listing (unwrap! (map-get? market-listings listing-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get seller listing)) err-unauthorized)
    (asserts! (is-eq (get status listing) "active") err-already-sold)
    
    (map-set market-listings listing-id (merge listing {
      status: "cancelled"
    }))
    
    (ok true)
  )
)

;; Update listing price
(define-public (update-listing-price (listing-id uint) (new-price uint))
  (let 
    (
      (listing (unwrap! (map-get? market-listings listing-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get seller listing)) err-unauthorized)
    (asserts! (is-eq (get status listing) "active") err-already-sold)
    (asserts! (> new-price u0) err-invalid-listing)
    
    (map-set market-listings listing-id (merge listing {
      asking-price: new-price
    }))
    
    (ok true)
  )
)

;; Read Only Functions

(define-read-only (get-listing (listing-id uint))
  (map-get? market-listings listing-id)
)

(define-read-only (get-escrow-info (listing-id uint))
  (map-get? escrow-payments listing-id)
)

(define-read-only (get-condition-report (listing-id uint))
  (map-get? condition-reports listing-id)
)

(define-read-only (get-sale-history (listing-id uint))
  (map-get? sales-history listing-id)
)

(define-read-only (calculate-fees (price uint))
  (let 
    (
      (platform-fee-amount (/ (* price platform-fee) u10000))
      (brand-royalty-amount (/ (* price u500) u10000))
    )
    {
      platform-fee: platform-fee-amount,
      brand-royalty: brand-royalty-amount,
      seller-receives: (- price (+ platform-fee-amount brand-royalty-amount))
    }
  )
)

(define-read-only (get-market-stats)
  {
    next-listing-id: (var-get next-listing-id),
    total-volume: (var-get total-volume),
    total-royalties-paid: (var-get total-royalties-paid),
    platform-fee-rate: platform-fee
  }
)

