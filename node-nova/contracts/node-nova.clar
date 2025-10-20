;; NodeNova - Decentralized Media Licensing Platform
;; Core smart contract for media asset tokenization and licensing

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-insufficient-payment (err u103))
(define-constant err-license-expired (err u104))
(define-constant err-already-exists (err u105))

;; Data Variables
(define-data-var asset-nonce uint u0)
(define-data-var license-nonce uint u0)
(define-data-var platform-fee-percentage uint u250) ;; 2.5% (basis points)

;; Data Maps
(define-map media-assets
    { asset-id: uint }
    {
        creator: principal,
        asset-hash: (string-ascii 64),
        base-price: uint,
        total-supply: uint,
        available-supply: uint,
        created-at: uint,
        active: bool
    }
)

(define-map licenses
    { license-id: uint }
    {
        asset-id: uint,
        licensee: principal,
        license-type: (string-ascii 20),
        price-paid: uint,
        issued-at: uint,
        expires-at: uint,
        geographic-restriction: (string-ascii 10),
        active: bool
    }
)

(define-map royalty-shares
    { asset-id: uint, holder: principal }
    { share-percentage: uint }
)

(define-map creator-earnings
    { creator: principal }
    { total-earned: uint }
)

;; Private Functions
(define-private (calculate-platform-fee (amount uint))
    (/ (* amount (var-get platform-fee-percentage)) u10000)
)

(define-private (distribute-royalty (asset-id uint) (amount uint))
    (let
        (
            (asset (unwrap! (map-get? media-assets { asset-id: asset-id }) false))
            (platform-fee (calculate-platform-fee amount))
            (creator-amount (- amount platform-fee))
        )
        (map-set creator-earnings
            { creator: (get creator asset) }
            { total-earned: (+ 
                (default-to u0 (get total-earned (map-get? creator-earnings { creator: (get creator asset) })))
                creator-amount
            )}
        )
        true
    )
)

;; Public Functions

;; Register a new media asset
(define-public (register-asset (asset-hash (string-ascii 64)) (base-price uint) (total-supply uint))
    (let
        (
            (new-asset-id (+ (var-get asset-nonce) u1))
        )
        (asserts! (> base-price u0) err-insufficient-payment)
        (asserts! (> total-supply u0) err-insufficient-payment)
        
        (map-set media-assets
            { asset-id: new-asset-id }
            {
                creator: tx-sender,
                asset-hash: asset-hash,
                base-price: base-price,
                total-supply: total-supply,
                available-supply: total-supply,
                created-at: block-height,
                active: true
            }
        )
        
        (var-set asset-nonce new-asset-id)
        (ok new-asset-id)
    )
)

;; Purchase a license for a media asset
(define-public (purchase-license 
    (asset-id uint) 
    (license-type (string-ascii 20))
    (duration-blocks uint)
    (geo-restriction (string-ascii 10)))
    (let
        (
            (asset (unwrap! (map-get? media-assets { asset-id: asset-id }) err-not-found))
            (price (get base-price asset))
            (new-license-id (+ (var-get license-nonce) u1))
            (expires-at (+ block-height duration-blocks))
        )
        (asserts! (get active asset) err-not-found)
        (asserts! (> (get available-supply asset) u0) err-insufficient-payment)
        
        ;; Transfer payment
        (try! (stx-transfer? price tx-sender (as-contract tx-sender)))
        
        ;; Distribute royalty
        (distribute-royalty asset-id price)
        
        ;; Create license
        (map-set licenses
            { license-id: new-license-id }
            {
                asset-id: asset-id,
                licensee: tx-sender,
                license-type: license-type,
                price-paid: price,
                issued-at: block-height,
                expires-at: expires-at,
                geographic-restriction: geo-restriction,
                active: true
            }
        )
        
        ;; Update available supply
        (map-set media-assets
            { asset-id: asset-id }
            (merge asset { available-supply: (- (get available-supply asset) u1) })
        )
        
        (var-set license-nonce new-license-id)
        (ok new-license-id)
    )
)

;; Update asset pricing
(define-public (update-asset-price (asset-id uint) (new-price uint))
    (let
        (
            (asset (unwrap! (map-get? media-assets { asset-id: asset-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender (get creator asset)) err-unauthorized)
        (asserts! (> new-price u0) err-insufficient-payment)
        
        (map-set media-assets
            { asset-id: asset-id }
            (merge asset { base-price: new-price })
        )
        (ok true)
    )
)

;; Verify license validity
(define-public (verify-license (license-id uint))
    (let
        (
            (license (unwrap! (map-get? licenses { license-id: license-id }) err-not-found))
        )
        (asserts! (get active license) err-license-expired)
        (asserts! (< block-height (get expires-at license)) err-license-expired)
        (ok true)
    )
)

;; Deactivate asset (creator only)
(define-public (deactivate-asset (asset-id uint))
    (let
        (
            (asset (unwrap! (map-get? media-assets { asset-id: asset-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender (get creator asset)) err-unauthorized)
        
        (map-set media-assets
            { asset-id: asset-id }
            (merge asset { active: false })
        )
        (ok true)
    )
)

;; Withdraw creator earnings
(define-public (withdraw-earnings)
    (let
        (
            (earnings (default-to { total-earned: u0 } (map-get? creator-earnings { creator: tx-sender })))
            (amount (get total-earned earnings))
        )
        (asserts! (> amount u0) err-insufficient-payment)
        
        ;; Transfer earnings from contract to creator
        (try! (as-contract (stx-transfer? amount tx-sender tx-sender)))
        
        ;; Reset earnings
        (map-set creator-earnings
            { creator: tx-sender }
            { total-earned: u0 }
        )
        (ok amount)
    )
)

;; Read-only Functions

;; Get asset details
(define-read-only (get-asset (asset-id uint))
    (map-get? media-assets { asset-id: asset-id })
)

;; Get license details
(define-read-only (get-license (license-id uint))
    (map-get? licenses { license-id: license-id })
)

;; Get creator earnings
(define-read-only (get-creator-earnings (creator principal))
    (default-to { total-earned: u0 } (map-get? creator-earnings { creator: creator }))
)

;; Get current asset count
(define-read-only (get-asset-count)
    (ok (var-get asset-nonce))
)

;; Get current license count
(define-read-only (get-license-count)
    (ok (var-get license-nonce))
)

;; Check if license is valid for a user
(define-read-only (is-license-valid (license-id uint) (user principal))
    (match (map-get? licenses { license-id: license-id })
        license (and 
            (is-eq (get licensee license) user)
            (get active license)
            (< block-height (get expires-at license))
        )
        false
    )
)