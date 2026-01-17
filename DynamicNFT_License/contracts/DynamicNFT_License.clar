;; Dynamic NFT Patent Licensing System
;; A decentralized platform for tokenizing patents as NFTs with dynamic licensing capabilities

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-license-expired (err u105))
(define-constant err-patent-not-active (err u106))
(define-constant err-insufficient-payment (err u107))
(define-constant err-license-active (err u108))
(define-constant err-invalid-duration (err u109))
(define-constant err-transfer-disabled (err u110))
(define-constant err-royalty-too-high (err u111))
(define-constant err-invalid-territory (err u112))
(define-constant err-invalid-status (err u113))

;; NFT Definition
(define-non-fungible-token patent-nft uint)

;; Data Variables
(define-data-var patent-nonce uint u0)
(define-data-var license-nonce uint u0)
(define-data-var platform-fee-percent uint u3) ;; 3% platform fee
(define-data-var total-patents-minted uint u0)
(define-data-var current-time uint u0) ;; Simulated timestamp counter

;; Patent Status
(define-constant status-active u1)
(define-constant status-suspended u2)
(define-constant status-expired u3)
(define-constant status-transferred u4)

;; License Types
(define-constant license-exclusive u1)
(define-constant license-non-exclusive u2)
(define-constant license-sublicensable u3)

;; Territory Codes (simplified)
(define-constant territory-global u1)
(define-constant territory-us u2)
(define-constant territory-eu u3)
(define-constant territory-asia u4)

;; Data Maps

;; Patent metadata structure
(define-map patents
    { patent-id: uint }
    {
        owner: principal,
        patent-number: (string-ascii 50),
        title: (string-ascii 200),
        description: (string-ascii 1000),
        filing-date: uint,
        expiration-date: uint,
        status: uint,
        royalty-percentage: uint, ;; Base royalty percentage (0-100)
        license-price: uint, ;; Price per license period
        metadata-uri: (string-ascii 256),
        total-licenses-issued: uint,
        total-royalties-earned: uint,
        transferable: bool,
        created-at: uint
    }
)

;; License structure
(define-map licenses
    { license-id: uint }
    {
        patent-id: uint,
        licensee: principal,
        license-type: uint,
        territory: uint,
        start-date: uint,
        end-date: uint,
        price-paid: uint,
        royalty-percentage: uint,
        active: bool,
        usage-count: uint,
        revenue-generated: uint,
        granted-at: uint
    }
)

;; Track active licenses per patent per user
(define-map user-patent-licenses
    { patent-id: uint, licensee: principal }
    { license-id: uint, active: bool }
)
;; Track patent ownership history
(define-map ownership-history
    { patent-id: uint, timestamp: uint }
    { previous-owner: principal, new-owner: principal }
)

;; Dynamic pricing factors
(define-map pricing-factors
    { patent-id: uint }
    {
        demand-multiplier: uint, ;; Multiplier based on demand (100 = 1x, 200 = 2x)
        time-decay-factor: uint, ;; Adjustment based on time remaining
        exclusivity-premium: uint ;; Premium for exclusive licenses
    }
)

;; Royalty tracking per licensee
(define-map royalty-ledger
    { patent-id: uint, licensee: principal, period: uint }
    { amount-due: uint, amount-paid: uint, last-updated: uint }
)

;; Patent statistics
(define-map patent-stats
    { patent-id: uint }
    {
        total-revenue: uint,
        active-licenses: uint,
        times-licensed: uint,
        average-license-duration: uint
    }
)

;; User statistics
(define-map user-stats
    { user: principal }
    {
        patents-owned: uint,
        licenses-held: uint,
        total-paid-licenses: uint,
        total-earned-royalties: uint
    }
)

;; Helper function to get current timestamp
(define-private (get-time)
    (var-get current-time)
)

;; Helper function to increment time (for testing/simulation)
(define-public (increment-time (seconds uint))
    (begin
        (var-set current-time (+ (get-time) seconds))
        (ok (get-time))
    )
)

;; SIP-09 NFT Trait Implementation
(define-read-only (get-last-token-id)
    (ok (var-get patent-nonce))
)

(define-read-only (get-token-uri (patent-id uint))
    (ok (some (get metadata-uri (default-to 
        { owner: contract-owner, patent-number: "", title: "", description: "", 
          filing-date: u0, expiration-date: u0, status: u0, royalty-percentage: u0,
          license-price: u0, metadata-uri: "", total-licenses-issued: u0,
          total-royalties-earned: u0, transferable: true, created-at: u0 }
        (map-get? patents { patent-id: patent-id })
    ))))
)

(define-read-only (get-owner (patent-id uint))
    (ok (nft-get-owner? patent-nft patent-id))
)

;; Read-only functions

(define-read-only (get-patent (patent-id uint))
    (map-get? patents { patent-id: patent-id })
)

(define-read-only (get-license (license-id uint))
    (map-get? licenses { license-id: license-id })
)

(define-read-only (get-user-license (patent-id uint) (licensee principal))
    (map-get? user-patent-licenses { patent-id: patent-id, licensee: licensee })
)

(define-read-only (get-patent-stats (patent-id uint))
    (default-to
        { total-revenue: u0, active-licenses: u0, times-licensed: u0, average-license-duration: u0 }
        (map-get? patent-stats { patent-id: patent-id })
    )
)

(define-read-only (get-user-stats (user principal))
    (default-to
        { patents-owned: u0, licenses-held: u0, total-paid-licenses: u0, total-earned-royalties: u0 }
        (map-get? user-stats { user: user })
    )
)

(define-read-only (get-pricing-factors (patent-id uint))
    (default-to
        { demand-multiplier: u100, time-decay-factor: u100, exclusivity-premium: u150 }
        (map-get? pricing-factors { patent-id: patent-id })
    )
)

(define-read-only (get-current-time)
    (ok (get-time))
)

(define-read-only (is-license-active (license-id uint))
    (match (get-license license-id)
        license-data (and 
            (get active license-data)
            (>= (get-time) (get start-date license-data))
            (< (get-time) (get end-date license-data))
        )
        false
    )
)

(define-read-only (is-patent-expired (patent-id uint))
    (match (get-patent patent-id)
        patent-data (>= (get-time) (get expiration-date patent-data))
        true
    )
)

(define-read-only (calculate-dynamic-price (patent-id uint) (license-type uint))
    (let
        (
            (patent (unwrap! (get-patent patent-id) u0))
            (base-price (get license-price patent))
            (factors (get-pricing-factors patent-id))
            (demand-mult (get demand-multiplier factors))
            (time-decay (get time-decay-factor factors))
        )
        (if (is-eq license-type license-exclusive)
            ;; Exclusive license with premium
            (/ (* (* base-price demand-mult) (get exclusivity-premium factors)) u10000)
            ;; Non-exclusive license
            (/ (* (* base-price demand-mult) time-decay) u10000)
        )
    )
)

(define-read-only (get-royalty-info (patent-id uint) (licensee principal) (period uint))
    (map-get? royalty-ledger { patent-id: patent-id, licensee: licensee, period: period })
)

(define-read-only (get-total-patents-minted)
    (var-get total-patents-minted)
)

;; Public functions

;; Mint a new patent NFT
(define-public (mint-patent
    (patent-number (string-ascii 50))
    (title (string-ascii 200))
    (description (string-ascii 1000))
    (filing-date uint)
    (validity-duration uint) ;; Duration in seconds
    (royalty-percentage uint)
    (license-price uint)
    (metadata-uri (string-ascii 256))
    (transferable bool))
    (let
        (
            (patent-id (+ (var-get patent-nonce) u1))
            (current-timestamp (get-time))
            (expiration-date (+ current-timestamp validity-duration))
        )
        ;; Validations
        (asserts! (<= royalty-percentage u100) err-royalty-too-high)
        (asserts! (> license-price u0) err-invalid-amount)
        (asserts! (> validity-duration u0) err-invalid-duration)
        
        ;; Mint NFT
        (try! (nft-mint? patent-nft patent-id tx-sender))
        
        ;; Create patent record
        (map-set patents
            { patent-id: patent-id }
            {
                owner: tx-sender,
                patent-number: patent-number,
                title: title,
                description: description,
                filing-date: filing-date,
                expiration-date: expiration-date,
                status: status-active,
                royalty-percentage: royalty-percentage,
                license-price: license-price,
                metadata-uri: metadata-uri,
                total-licenses-issued: u0,
                total-royalties-earned: u0,
                transferable: transferable,
                created-at: current-timestamp
            }
        )
        
        ;; Initialize pricing factors
        (map-set pricing-factors
            { patent-id: patent-id }
            { demand-multiplier: u100, time-decay-factor: u100, exclusivity-premium: u150 }
        )
        
        ;; Initialize stats
        (map-set patent-stats
            { patent-id: patent-id }
            { total-revenue: u0, active-licenses: u0, times-licensed: u0, average-license-duration: u0 }
        )
        
        ;; Update user stats
        (update-user-patents-owned tx-sender true)
        
        ;; Update counters
        (var-set patent-nonce patent-id)
        (var-set total-patents-minted (+ (var-get total-patents-minted) u1))
        
        (ok patent-id)
    )
)

;; Purchase a license for a patent
(define-public (purchase-license
    (patent-id uint)
    (license-type uint)
    (territory uint)
    (duration-seconds uint))
    (let
        (
            (patent (unwrap! (get-patent patent-id) err-not-found))
            (license-id (+ (var-get license-nonce) u1))
            (dynamic-price (calculate-dynamic-price patent-id license-type))
            (platform-fee (/ (* dynamic-price (var-get platform-fee-percent)) u100))
            (patent-owner-payment (- dynamic-price platform-fee))
            (current-timestamp (get-time))
            (end-date (+ current-timestamp duration-seconds))
            (existing-license (get-user-license patent-id tx-sender))
        )
        ;; Validations
        (asserts! (is-eq (get status patent) status-active) err-patent-not-active)
        (asserts! (not (is-patent-expired patent-id)) err-license-expired)
        (asserts! (> duration-seconds u0) err-invalid-duration)
        (asserts! (<= territory territory-asia) err-invalid-territory)
        
        ;; Check if user already has active license
        (asserts! (match existing-license
            existing (not (get active existing))
            true
        ) err-license-active)
        
        ;; Transfer payment to patent owner
        (try! (stx-transfer? patent-owner-payment tx-sender (get owner patent)))
        
        ;; Transfer platform fee
        (try! (stx-transfer? platform-fee tx-sender contract-owner))
        
        ;; Create license
        (map-set licenses
            { license-id: license-id }
            {
                patent-id: patent-id,
                licensee: tx-sender,
                license-type: license-type,
                territory: territory,
                start-date: current-timestamp,
                end-date: end-date,
                price-paid: dynamic-price,
                royalty-percentage: (get royalty-percentage patent),
                active: true,
                usage-count: u0,
                revenue-generated: u0,
                granted-at: current-timestamp
            }
        )
        
        ;; Link license to user and patent
        (map-set user-patent-licenses
            { patent-id: patent-id, licensee: tx-sender }
            { license-id: license-id, active: true }
        )
        
        ;; Update patent data
        (map-set patents
            { patent-id: patent-id }
            (merge patent { 
                total-licenses-issued: (+ (get total-licenses-issued patent) u1)
            })
        )
        
        ;; Update statistics
        (update-patent-stats patent-id dynamic-price duration-seconds)
        (update-user-stats-license tx-sender dynamic-price)
        (update-demand-multiplier patent-id)
        
        ;; Increment nonce
        (var-set license-nonce license-id)
        
        (ok license-id)
    )
)

;; Report usage and pay royalties
(define-public (report-usage-and-pay-royalty
    (license-id uint)
    (revenue-amount uint)
    (period uint))
    (let
        (
            (license (unwrap! (get-license license-id) err-not-found))
            (patent-id (get patent-id license))
            (patent (unwrap! (get-patent patent-id) err-not-found))
            (royalty-amount (/ (* revenue-amount (get royalty-percentage license)) u100))
            (platform-fee (/ (* royalty-amount (var-get platform-fee-percent)) u100))
            (patent-owner-royalty (- royalty-amount platform-fee))
            (current-timestamp (get-time))
        )
        ;; Validations
        (asserts! (is-eq tx-sender (get licensee license)) err-unauthorized)
        (asserts! (is-license-active license-id) err-license-expired)
        (asserts! (> revenue-amount u0) err-invalid-amount)
        
        ;; Transfer royalty to patent owner
        (try! (stx-transfer? patent-owner-royalty tx-sender (get owner patent)))
        
        ;; Transfer platform fee
        (try! (stx-transfer? platform-fee tx-sender contract-owner))
        
        ;; Update license usage
        (map-set licenses
            { license-id: license-id }
            (merge license {
                usage-count: (+ (get usage-count license) u1),
                revenue-generated: (+ (get revenue-generated license) revenue-amount)
            })
        )
        
        ;; Update royalty ledger
        (map-set royalty-ledger
            { patent-id: patent-id, licensee: tx-sender, period: period }
            {
                amount-due: royalty-amount,
                amount-paid: royalty-amount,
                last-updated: current-timestamp
            }
        )
        
        ;; Update patent total royalties
        (map-set patents
            { patent-id: patent-id }
            (merge patent {
                total-royalties-earned: (+ (get total-royalties-earned patent) royalty-amount)
            })
        )
        
        ;; Update user stats
        (update-user-royalties-earned (get owner patent) patent-owner-royalty)
        
        (ok true)
    )
)

;; Renew an existing license
(define-public (renew-license (license-id uint) (additional-duration uint))
    (let
        (
            (license (unwrap! (get-license license-id) err-not-found))
            (patent-id (get patent-id license))
            (patent (unwrap! (get-patent patent-id) err-not-found))
            (new-end-date (+ (get end-date license) additional-duration))
            (renewal-price (calculate-dynamic-price patent-id (get license-type license)))
            (platform-fee (/ (* renewal-price (var-get platform-fee-percent)) u100))
            (patent-owner-payment (- renewal-price platform-fee))
        )
        ;; Validations
        (asserts! (is-eq tx-sender (get licensee license)) err-unauthorized)
        (asserts! (> additional-duration u0) err-invalid-duration)
        
        ;; Transfer payment
        (try! (stx-transfer? patent-owner-payment tx-sender (get owner patent)))
        (try! (stx-transfer? platform-fee tx-sender contract-owner))
        
        ;; Update license
        (map-set licenses
            { license-id: license-id }
            (merge license {
                end-date: new-end-date,
                active: true
            })
        )
        
        ;; Update user license tracking
        (map-set user-patent-licenses
            { patent-id: patent-id, licensee: tx-sender }
            { license-id: license-id, active: true }
        )
        
        (ok new-end-date)
    )
)

;; Transfer patent NFT (only if transferable)
(define-public (transfer-patent (patent-id uint) (recipient principal))
    (let
        (
            (patent (unwrap! (get-patent patent-id) err-not-found))
            (current-timestamp (get-time))
        )
        ;; Validations
        (asserts! (is-eq tx-sender (get owner patent)) err-unauthorized)
        (asserts! (get transferable patent) err-transfer-disabled)
        
        ;; Transfer NFT
        (try! (nft-transfer? patent-nft patent-id tx-sender recipient))
        
        ;; Update patent owner
        (map-set patents
            { patent-id: patent-id }
            (merge patent { owner: recipient })
        )
        
        ;; Record ownership change
        (map-set ownership-history
            { patent-id: patent-id, timestamp: current-timestamp }
            { previous-owner: tx-sender, new-owner: recipient }
        )
        
        ;; Update user stats
        (update-user-patents-owned tx-sender false)
        (update-user-patents-owned recipient true)
        
        (ok true)
    )
)

;; Suspend a patent (owner only)
(define-public (suspend-patent (patent-id uint))
    (let
        (
            (patent (unwrap! (get-patent patent-id) err-not-found))
        )
        (asserts! (is-eq tx-sender (get owner patent)) err-unauthorized)
        
        (map-set patents
            { patent-id: patent-id }
            (merge patent { status: status-suspended })
        )
        
        (ok true)
    )
)

;; Reactivate a suspended patent
(define-public (reactivate-patent (patent-id uint))
    (let
        (
            (patent (unwrap! (get-patent patent-id) err-not-found))
        )
        (asserts! (is-eq tx-sender (get owner patent)) err-unauthorized)
        (asserts! (is-eq (get status patent) status-suspended) err-invalid-status)
        
        (map-set patents
            { patent-id: patent-id }
            (merge patent { status: status-active })
        )
        
        (ok true)
    )
)

;; Update patent metadata URI
(define-public (update-metadata (patent-id uint) (new-uri (string-ascii 256)))
    (let
        (
            (patent (unwrap! (get-patent patent-id) err-not-found))
        )
        (asserts! (is-eq tx-sender (get owner patent)) err-unauthorized)
        
        (map-set patents
            { patent-id: patent-id }
            (merge patent { metadata-uri: new-uri })
        )
        
        (ok true)
    )
)

;; Update base license price
(define-public (update-license-price (patent-id uint) (new-price uint))
    (let
        (
            (patent (unwrap! (get-patent patent-id) err-not-found))
        )
        (asserts! (is-eq tx-sender (get owner patent)) err-unauthorized)
        (asserts! (> new-price u0) err-invalid-amount)
        
        (map-set patents
            { patent-id: patent-id }
            (merge patent { license-price: new-price })
        )
        
        (ok true)
    )
)

;; Revoke a license (owner only, with refund calculation)
(define-public (revoke-license (license-id uint))
    (let
        (
            (license (unwrap! (get-license license-id) err-not-found))
            (patent-id (get patent-id license))
            (patent (unwrap! (get-patent patent-id) err-not-found))
            (current-timestamp (get-time))
            (time-remaining (if (> (get end-date license) current-timestamp)
                (- (get end-date license) current-timestamp)
                u0))
            (total-duration (- (get end-date license) (get start-date license)))
            (refund-amount (if (> total-duration u0)
                (/ (* (get price-paid license) time-remaining) total-duration)
                u0))
        )
        ;; Only patent owner can revoke
        (asserts! (is-eq tx-sender (get owner patent)) err-unauthorized)
        (asserts! (is-license-active license-id) err-license-expired)
        
        ;; Calculate and transfer refund
        (if (> refund-amount u0)
            (try! (as-contract (stx-transfer? refund-amount tx-sender (get licensee license))))
            true
        )
        
        ;; Deactivate license
        (map-set licenses
            { license-id: license-id }
            (merge license { active: false })
        )
        
        ;; Update user license tracking
        (map-set user-patent-licenses
            { patent-id: patent-id, licensee: (get licensee license) }
            { license-id: license-id, active: false }
        )
        
        (ok refund-amount)
    )
)

;; Admin function to set platform fee
(define-public (set-platform-fee (new-fee uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-fee u10) err-invalid-amount) ;; Max 10% fee
        (var-set platform-fee-percent new-fee)
        (ok true)
    )
)

;; Helper functions

(define-private (update-user-patents-owned (user principal) (increment bool))
    (let
        (
            (stats (get-user-stats user))
            (current (get patents-owned stats))
        )
        (map-set user-stats
            { user: user }
            (merge stats { 
                patents-owned: (if increment (+ current u1) (- current u1))
            })
        )
    )
)

(define-private (update-user-stats-license (user principal) (amount uint))
    (let
        (
            (stats (get-user-stats user))
        )
        (map-set user-stats
            { user: user }
            (merge stats {
                licenses-held: (+ (get licenses-held stats) u1),
                total-paid-licenses: (+ (get total-paid-licenses stats) amount)
            })
        )
    )
)

(define-private (update-user-royalties-earned (user principal) (amount uint))
    (let
        (
            (stats (get-user-stats user))
        )
        (map-set user-stats
            { user: user }
            (merge stats {
                total-earned-royalties: (+ (get total-earned-royalties stats) amount)
            })
        )
    )
)

(define-private (update-patent-stats (patent-id uint) (revenue uint) (duration uint))
    (let
        (
            (stats (get-patent-stats patent-id))
            (new-times-licensed (+ (get times-licensed stats) u1))
            (current-avg (get average-license-duration stats))
            (new-avg (/ (+ (* current-avg (get times-licensed stats)) duration) new-times-licensed))
        )
        (map-set patent-stats
            { patent-id: patent-id }
            {
                total-revenue: (+ (get total-revenue stats) revenue),
                active-licenses: (+ (get active-licenses stats) u1),
                times-licensed: new-times-licensed,
                average-license-duration: new-avg
            }
        )
    )
)

(define-private (update-demand-multiplier (patent-id uint))
    (let
        (
            (factors (get-pricing-factors patent-id))
            (stats (get-patent-stats patent-id))
            (times-licensed (get times-licensed stats))
            ;; Increase multiplier by 10% for every 5 licenses
            (new-multiplier (+ u100 (* (/ times-licensed u5) u10)))
        )
        (map-set pricing-factors
            { patent-id: patent-id }
            (merge factors { demand-multiplier: new-multiplier })
        )
    )
)