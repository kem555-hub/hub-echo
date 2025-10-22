;; HubEcho - Decentralized Metaverse Gaming Platform

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-insufficient-balance (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-invalid-amount (err u105))

;; Data Variables
(define-data-var land-id-nonce uint u0)
(define-data-var base-land-price uint u1000000) ;; in microSTX
(define-data-var governance-fee-percentage uint u5) ;; 5%

;; Data Maps

;; Land Registry - stores land ownership and properties
(define-map lands
    { land-id: uint }
    {
        owner: principal,
        ecosystem-health: uint, ;; 0-100 scale
        resource-level: uint,
        last-updated: uint,
        territory-size: uint
    }
)

;; Player Accounts - tracks player resources and tokens
(define-map player-accounts
    { player: principal }
    {
        eco-tokens: uint, ;; Primary governance token
        resource-tokens: uint, ;; Secondary utility token
        total-lands: uint,
        reputation-score: uint
    }
)

;; Ecosystem Impact - tracks environmental metrics
(define-map ecosystem-impacts
    { land-id: uint }
    {
        biodiversity-score: uint,
        carbon-offset: uint,
        conservation-actions: uint,
        neighboring-bonus: uint
    }
)

;; Land Tax Records
(define-map land-taxes
    { land-id: uint }
    {
        tax-rate: uint,
        last-payment: uint,
        accumulated-tax: uint
    }
)

;; Read-only functions

(define-read-only (get-land (land-id uint))
    (map-get? lands { land-id: land-id })
)

(define-read-only (get-player-account (player principal))
    (map-get? player-accounts { player: player })
)

(define-read-only (get-ecosystem-impact (land-id uint))
    (map-get? ecosystem-impacts { land-id: land-id })
)

(define-read-only (get-land-tax (land-id uint))
    (map-get? land-taxes { land-id: land-id })
)

(define-read-only (get-base-land-price)
    (ok (var-get base-land-price))
)

(define-read-only (get-land-owner (land-id uint))
    (match (get-land land-id)
        land-data (ok (get owner land-data))
        err-not-found
    )
)

;; Private functions

(define-private (calculate-resource-generation (ecosystem-health uint))
    ;; Simple formula: resources = health / 10
    (/ ecosystem-health u10)
)

(define-private (calculate-tax-rate (territory-size uint))
    ;; Tax rate increases with territory size
    (+ u10 (/ territory-size u5))
)

;; Public functions

;; Initialize player account
(define-public (initialize-player)
    (let
        (
            (player tx-sender)
        )
        (match (get-player-account player)
            account err-already-exists
            (ok (map-set player-accounts
                { player: player }
                {
                    eco-tokens: u1000, ;; Starting tokens
                    resource-tokens: u500,
                    total-lands: u0,
                    reputation-score: u0
                }
            ))
        )
    )
)

;; Purchase land
(define-public (purchase-land (territory-size uint))
    (let
        (
            (buyer tx-sender)
            (new-land-id (+ (var-get land-id-nonce) u1))
            (land-price (var-get base-land-price))
        )
        ;; Transfer payment
        (try! (stx-transfer? land-price buyer contract-owner))
        
        ;; Create new land
        (map-set lands
            { land-id: new-land-id }
            {
                owner: buyer,
                ecosystem-health: u50, ;; Starting health
                resource-level: u0,
                last-updated: block-height,
                territory-size: territory-size
            }
        )
        
        ;; Initialize ecosystem impact
        (map-set ecosystem-impacts
            { land-id: new-land-id }
            {
                biodiversity-score: u25,
                carbon-offset: u0,
                conservation-actions: u0,
                neighboring-bonus: u0
            }
        )
        
        ;; Initialize land tax
        (map-set land-taxes
            { land-id: new-land-id }
            {
                tax-rate: (calculate-tax-rate territory-size),
                last-payment: block-height,
                accumulated-tax: u0
            }
        )
        
        ;; Update player account
        (match (get-player-account buyer)
            account (map-set player-accounts
                { player: buyer }
                (merge account { total-lands: (+ (get total-lands account) u1) })
            )
            ;; If account doesn't exist, create it
            (map-set player-accounts
                { player: buyer }
                {
                    eco-tokens: u1000,
                    resource-tokens: u500,
                    total-lands: u1,
                    reputation-score: u0
                }
            )
        )
        
        ;; Update land ID nonce
        (var-set land-id-nonce new-land-id)
        
        (ok new-land-id)
    )
)

;; Perform conservation action
(define-public (conserve-ecosystem (land-id uint) (action-type uint))
    (let
        (
            (caller tx-sender)
            (land-data (unwrap! (get-land land-id) err-not-found))
            (player-data (unwrap! (get-player-account caller) err-not-found))
            (impact-data (unwrap! (get-ecosystem-impact land-id) err-not-found))
        )
        ;; Check ownership
        (asserts! (is-eq caller (get owner land-data)) err-unauthorized)
        
        ;; Require resource tokens
        (asserts! (>= (get resource-tokens player-data) u10) err-insufficient-balance)
        
        ;; Update ecosystem health
        (let
            (
                (new-health (+ (get ecosystem-health land-data) u5))
                (capped-health (if (<= new-health u100) new-health u100))
            )
            (map-set lands
                { land-id: land-id }
                (merge land-data {
                    ecosystem-health: capped-health,
                    last-updated: block-height
                })
            )
            
            ;; Update ecosystem impact
            (map-set ecosystem-impacts
                { land-id: land-id }
                (merge impact-data {
                    conservation-actions: (+ (get conservation-actions impact-data) u1),
                    biodiversity-score: (+ (get biodiversity-score impact-data) u3),
                    carbon-offset: (+ (get carbon-offset impact-data) u1)
                })
            )
            
            ;; Deduct resource tokens and add reputation
            (map-set player-accounts
                { player: caller }
                (merge player-data {
                    resource-tokens: (- (get resource-tokens player-data) u10),
                    reputation-score: (+ (get reputation-score player-data) u1)
                })
            )
            
            (ok capped-health)
        )
    )
)

;; Harvest resources
(define-public (harvest-resources (land-id uint))
    (let
        (
            (caller tx-sender)
            (land-data (unwrap! (get-land land-id) err-not-found))
            (player-data (unwrap! (get-player-account caller) err-not-found))
        )
        ;; Check ownership
        (asserts! (is-eq caller (get owner land-data)) err-unauthorized)
        
        ;; Calculate resources based on ecosystem health
        (let
            (
                (generated-resources (calculate-resource-generation (get ecosystem-health land-data)))
            )
            ;; Update land
            (map-set lands
                { land-id: land-id }
                (merge land-data {
                    resource-level: u0,
                    last-updated: block-height
                })
            )
            
            ;; Credit player account
            (map-set player-accounts
                { player: caller }
                (merge player-data {
                    resource-tokens: (+ (get resource-tokens player-data) generated-resources)
                })
            )
            
            (ok generated-resources)
        )
    )
)

;; Pay land tax
(define-public (pay-land-tax (land-id uint))
    (let
        (
            (caller tx-sender)
            (land-data (unwrap! (get-land land-id) err-not-found))
            (tax-data (unwrap! (get-land-tax land-id) err-not-found))
            (player-data (unwrap! (get-player-account caller) err-not-found))
            (tax-amount (get tax-rate tax-data))
        )
        ;; Check ownership
        (asserts! (is-eq caller (get owner land-data)) err-unauthorized)
        
        ;; Check sufficient tokens
        (asserts! (>= (get eco-tokens player-data) tax-amount) err-insufficient-balance)
        
        ;; Deduct tax from player
        (map-set player-accounts
            { player: caller }
            (merge player-data {
                eco-tokens: (- (get eco-tokens player-data) tax-amount)
            })
        )
        
        ;; Update tax record
        (map-set land-taxes
            { land-id: land-id }
            (merge tax-data {
                last-payment: block-height,
                accumulated-tax: u0
            })
        )
        
        (ok tax-amount)
    )
)

;; Award eco tokens (governance token)
(define-public (award-eco-tokens (recipient principal) (amount uint))
    (begin
        ;; Only contract owner can award tokens
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (> amount u0) err-invalid-amount)
        
        (match (get-player-account recipient)
            account (ok (map-set player-accounts
                { player: recipient }
                (merge account {
                    eco-tokens: (+ (get eco-tokens account) amount)
                })
            ))
            ;; Create account if doesn't exist
            (ok (map-set player-accounts
                { player: recipient }
                {
                    eco-tokens: amount,
                    resource-tokens: u0,
                    total-lands: u0,
                    reputation-score: u0
                }
            ))
        )
    )
)

;; Transfer land ownership
(define-public (transfer-land (land-id uint) (new-owner principal))
    (let
        (
            (caller tx-sender)
            (land-data (unwrap! (get-land land-id) err-not-found))
        )
        ;; Check ownership
        (asserts! (is-eq caller (get owner land-data)) err-unauthorized)
        
        ;; Update old owner stats
        (match (get-player-account caller)
            account (map-set player-accounts
                { player: caller }
                (merge account {
                    total-lands: (- (get total-lands account) u1)
                })
            )
            true ;; Continue if account doesn't exist
        )
        
        ;; Update new owner stats
        (match (get-player-account new-owner)
            account (map-set player-accounts
                { player: new-owner }
                (merge account {
                    total-lands: (+ (get total-lands account) u1)
                })
            )
            ;; Create account for new owner
            (map-set player-accounts
                { player: new-owner }
                {
                    eco-tokens: u1000,
                    resource-tokens: u500,
                    total-lands: u1,
                    reputation-score: u0
                }
            )
        )
        
        ;; Transfer land
        (ok (map-set lands
            { land-id: land-id }
            (merge land-data { owner: new-owner })
        ))
    )
)

;; Admin function to update base land price
(define-public (set-base-land-price (new-price uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (> new-price u0) err-invalid-amount)
        (ok (var-set base-land-price new-price))
    )
)