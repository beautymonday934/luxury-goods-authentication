;; Luxury NFT Registry Contract
;; Create digital certificates for luxury items, verify brand authenticity, track ownership transfers

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-unauthorized (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-brand (err u103))
(define-constant err-invalid-transfer (err u104))
(define-constant err-expired-warranty (err u105))

;; Data Variables
(define-data-var next-item-id uint u1)
(define-data-var platform-fee uint u250) ;; 2.5% platform fee
(define-data-var registry-name (string-ascii 32) "Luxury Authentication Registry")

;; Data Maps
(define-map luxury-items uint {
  brand: principal,
  item-name: (string-ascii 100),
  category: (string-ascii 50),
  model: (string-ascii 100),
  serial-number: (string-ascii 100),
  manufacturing-date: uint,
  retail-price: uint,
  current-owner: principal,
  authenticity-verified: bool,
  creation-timestamp: uint,
  last-transfer: uint,
  metadata-uri: (string-ascii 256)
})

(define-map brand-registry principal {
  brand-name: (string-ascii 50),
  verified: bool,
  registration-date: uint,
  total-items: uint,
  website: (string-ascii 100),
  contact-info: (string-ascii 200)
})

(define-map item-ownership-history uint {
  previous-owners: (list 10 {owner: principal, transfer-date: uint, price: (optional uint)}),
  total-transfers: uint
})

(define-map warranty-records uint {
  warranty-start: uint,
  warranty-duration: uint,
  warranty-terms: (string-ascii 300),
  is-active: bool,
  service-records: (list 5 {service-date: uint, description: (string-ascii 100)})
})

(define-map authentication-certificates uint {
  certificate-id: (string-ascii 100),
  authenticator: principal,
  authentication-date: uint,
  authentication-method: (string-ascii 100),
  certificate-hash: (buff 32),
  validity-period: uint
})

(define-map brand-royalties principal {
  royalty-percentage: uint,
  total-earned: uint,
  last-payout: uint
})

;; Public Functions

;; Register a luxury brand
(define-public (register-brand 
  (brand-name (string-ascii 50))
  (website (string-ascii 100))
  (contact-info (string-ascii 200)))
  (begin
    (asserts! (is-none (map-get? brand-registry tx-sender)) err-already-exists)
    
    (map-set brand-registry tx-sender {
      brand-name: brand-name,
      verified: false,
      registration-date: stacks-block-height,
      total-items: u0,
      website: website,
      contact-info: contact-info
    })
    
    ;; Set default royalty percentage (5%)
    (map-set brand-royalties tx-sender {
      royalty-percentage: u500, ;; 5%
      total-earned: u0,
      last-payout: stacks-block-height
    })
    
    (ok true)
  )
)

;; Verify a brand (admin function)
(define-public (verify-brand (brand principal))
  (let 
    (
      (brand-data (unwrap! (map-get? brand-registry brand) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    
    (map-set brand-registry brand (merge brand-data {
      verified: true
    }))
    
    (ok true)
  )
)

;; Create luxury item NFT certificate
(define-public (create-luxury-certificate
  (item-name (string-ascii 100))
  (category (string-ascii 50))
  (model (string-ascii 100))
  (serial-number (string-ascii 100))
  (manufacturing-date uint)
  (retail-price uint)
  (owner principal)
  (metadata-uri (string-ascii 256))
  (warranty-duration uint)
  (warranty-terms (string-ascii 300)))
  (let 
    (
      (item-id (var-get next-item-id))
      (brand-data (unwrap! (map-get? brand-registry tx-sender) err-not-found))
    )
    (asserts! (get verified brand-data) err-invalid-brand)
    
    ;; Create luxury item
    (map-set luxury-items item-id {
      brand: tx-sender,
      item-name: item-name,
      category: category,
      model: model,
      serial-number: serial-number,
      manufacturing-date: manufacturing-date,
      retail-price: retail-price,
      current-owner: owner,
      authenticity-verified: true,
      creation-timestamp: stacks-block-height,
      last-transfer: stacks-block-height,
      metadata-uri: metadata-uri
    })
    
    ;; Initialize ownership history
    (map-set item-ownership-history item-id {
      previous-owners: (list),
      total-transfers: u0
    })
    
    ;; Create warranty record
    (map-set warranty-records item-id {
      warranty-start: stacks-block-height,
      warranty-duration: warranty-duration,
      warranty-terms: warranty-terms,
      is-active: true,
      service-records: (list)
    })
    
    ;; Update brand stats
    (map-set brand-registry tx-sender (merge brand-data {
      total-items: (+ (get total-items brand-data) u1)
    }))
    
    (var-set next-item-id (+ item-id u1))
    (ok item-id)
  )
)

;; Transfer luxury item ownership
(define-public (transfer-ownership (item-id uint) (new-owner principal) (sale-price (optional uint)))
  (let 
    (
      (item (unwrap! (map-get? luxury-items item-id) err-not-found))
      (ownership-history (unwrap! (map-get? item-ownership-history item-id) err-not-found))
    )
    (asserts! (is-eq (get current-owner item) tx-sender) err-unauthorized)
    (asserts! (not (is-eq tx-sender new-owner)) err-invalid-transfer)
    
    ;; Update item ownership
    (map-set luxury-items item-id (merge item {
      current-owner: new-owner,
      last-transfer: stacks-block-height
    }))
    
    ;; Update ownership history
    (let 
      (
        (new-record {owner: tx-sender, transfer-date: stacks-block-height, price: sale-price})
        (updated-owners (unwrap-panic (as-max-len? (append (get previous-owners ownership-history) new-record) u10)))
      )
      (map-set item-ownership-history item-id {
        previous-owners: updated-owners,
        total-transfers: (+ (get total-transfers ownership-history) u1)
      })
    )
    
    (ok true)
  )
)

;; Add authentication certificate
(define-public (add-authentication-certificate
  (item-id uint)
  (certificate-id (string-ascii 100))
  (authentication-method (string-ascii 100))
  (certificate-hash (buff 32))
  (validity-period uint))
  (let 
    (
      (item (unwrap! (map-get? luxury-items item-id) err-not-found))
    )
    (asserts! (or (is-eq tx-sender (get brand item)) (is-eq tx-sender contract-owner)) err-unauthorized)
    
    (map-set authentication-certificates item-id {
      certificate-id: certificate-id,
      authenticator: tx-sender,
      authentication-date: stacks-block-height,
      authentication-method: authentication-method,
      certificate-hash: certificate-hash,
      validity-period: validity-period
    })
    
    (ok true)
  )
)

;; Add service record to warranty
(define-public (add-service-record 
  (item-id uint)
  (description (string-ascii 100)))
  (let 
    (
      (item (unwrap! (map-get? luxury-items item-id) err-not-found))
      (warranty (unwrap! (map-get? warranty-records item-id) err-not-found))
    )
    (asserts! (or (is-eq tx-sender (get brand item)) (is-eq tx-sender (get current-owner item))) err-unauthorized)
    (asserts! (get is-active warranty) err-expired-warranty)
    
    (let 
      (
        (new-record {service-date: stacks-block-height, description: description})
        (updated-records (unwrap-panic (as-max-len? (append (get service-records warranty) new-record) u5)))
      )
      (map-set warranty-records item-id (merge warranty {
        service-records: updated-records
      }))
    )
    
    (ok true)
  )
)

;; Update brand royalty percentage
(define-public (update-royalty-percentage (new-percentage uint))
  (let 
    (
      (brand-data (unwrap! (map-get? brand-registry tx-sender) err-not-found))
      (royalty-data (unwrap! (map-get? brand-royalties tx-sender) err-not-found))
    )
    (asserts! (get verified brand-data) err-unauthorized)
    (asserts! (<= new-percentage u1000) err-unauthorized) ;; Max 10%
    
    (map-set brand-royalties tx-sender (merge royalty-data {
      royalty-percentage: new-percentage
    }))
    
    (ok true)
  )
)

;; Update item metadata URI
(define-public (update-metadata-uri (item-id uint) (new-uri (string-ascii 256)))
  (let 
    (
      (item (unwrap! (map-get? luxury-items item-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get brand item)) err-unauthorized)
    
    (map-set luxury-items item-id (merge item {
      metadata-uri: new-uri
    }))
    
    (ok true)
  )
)

;; Read Only Functions

(define-read-only (get-luxury-item (item-id uint))
  (map-get? luxury-items item-id)
)

(define-read-only (get-brand-info (brand principal))
  (map-get? brand-registry brand)
)

(define-read-only (get-ownership-history (item-id uint))
  (map-get? item-ownership-history item-id)
)

(define-read-only (get-warranty-info (item-id uint))
  (map-get? warranty-records item-id)
)

(define-read-only (get-authentication-certificate (item-id uint))
  (map-get? authentication-certificates item-id)
)

(define-read-only (get-brand-royalties (brand principal))
  (map-get? brand-royalties brand)
)

(define-read-only (verify-authenticity (item-id uint))
  (match (map-get? luxury-items item-id)
    item (match (map-get? brand-registry (get brand item))
      brand-data {
        authenticity-verified: (get authenticity-verified item),
        brand-verified: (get verified brand-data),
        has-certificate: (is-some (map-get? authentication-certificates item-id)),
        warranty-active: (check-warranty-status item-id)
      }
      {
        authenticity-verified: false,
        brand-verified: false,
        has-certificate: false,
        warranty-active: false
      }
    )
    {
      authenticity-verified: false,
      brand-verified: false,
      has-certificate: false,
      warranty-active: false
    }
  )
)

(define-read-only (check-warranty-status (item-id uint))
  (let 
    (
      (warranty (unwrap! (map-get? warranty-records item-id) false))
    )
    (and 
      (get is-active warranty)
      (< stacks-block-height (+ (get warranty-start warranty) (get warranty-duration warranty)))
    )
  )
)

(define-read-only (get-registry-stats)
  {
    next-item-id: (var-get next-item-id),
    platform-fee: (var-get platform-fee),
    registry-name: (var-get registry-name)
  }
)

