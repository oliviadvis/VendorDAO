;; title: VendorDAO
;; version: 1.0.0
;; summary: Vendor governance platform enabling service provider selection through transparent rating oracles and performance-based contractor reputation mechanics
;; description: This contract manages vendor registration, ratings, reputation scores, and oracle-based performance tracking

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-not-authorized (err u103))
(define-constant err-invalid-rating (err u104))
(define-constant err-vendor-not-active (err u105))
(define-constant err-oracle-not-authorized (err u106))
(define-constant err-invalid-amount (err u107))
(define-constant err-insufficient-reputation (err u108))

;; Minimum reputation score for vendors (0-1000 scale)
(define-constant min-reputation-threshold u500)
(define-constant max-rating u5)
(define-constant rating-weight u10)

;; data vars
(define-data-var vendor-count uint u0)
(define-data-var rating-count uint u0)

;; data maps

;; Vendor profile storage
(define-map vendors
    principal
    {
        name: (string-ascii 50),
        description: (string-ascii 200),
        reputation-score: uint,
        total-ratings: uint,
        active: bool,
        registered-at: uint
    }
)

;; Oracle registry - authorized rating providers
(define-map oracles
    principal
    {
        name: (string-ascii 50),
        authorized: bool,
        ratings-submitted: uint
    }
)

;; Rating records - track individual ratings
(define-map ratings
    uint
    {
        vendor: principal,
        oracle: principal,
        rating: uint,
        comment: (string-ascii 200),
        timestamp: uint
    }
)

;; Vendor ratings index - for efficient lookup
(define-map vendor-rating-indices
    { vendor: principal, rating-id: uint }
    bool
)

;; Service proposals - vendors can bid on services
(define-map service-proposals
    uint
    {
        vendor: principal,
        service-description: (string-ascii 200),
        proposed-amount: uint,
        status: (string-ascii 20),
        created-at: uint
    }
)

(define-data-var proposal-count uint u0)

;; public functions

;; Register a new vendor
(define-public (register-vendor (name (string-ascii 50)) (description (string-ascii 200)))
    (let
        (
            (vendor-address tx-sender)
        )
        ;; Check if vendor already exists
        (asserts! (is-none (map-get? vendors vendor-address)) err-already-exists)

        ;; Register vendor with initial reputation
        (map-set vendors vendor-address {
            name: name,
            description: description,
            reputation-score: u500,
            total-ratings: u0,
            active: true,
            registered-at: stacks-block-height
        })

        ;; Increment vendor count
        (var-set vendor-count (+ (var-get vendor-count) u1))

        (ok true)
    )
)

;; Update vendor profile
(define-public (update-vendor-profile (description (string-ascii 200)))
    (let
        (
            (vendor-data (unwrap! (map-get? vendors tx-sender) err-not-found))
        )
        (map-set vendors tx-sender (merge vendor-data { description: description }))
        (ok true)
    )
)

;; Deactivate vendor account
(define-public (deactivate-vendor)
    (let
        (
            (vendor-data (unwrap! (map-get? vendors tx-sender) err-not-found))
        )
        (map-set vendors tx-sender (merge vendor-data { active: false }))
        (ok true)
    )
)

;; Reactivate vendor account
(define-public (reactivate-vendor)
    (let
        (
            (vendor-data (unwrap! (map-get? vendors tx-sender) err-not-found))
        )
        (map-set vendors tx-sender (merge vendor-data { active: true }))
        (ok true)
    )
)

;; Register a rating oracle (only contract owner)
(define-public (register-oracle (oracle-address principal) (name (string-ascii 50)))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-none (map-get? oracles oracle-address)) err-already-exists)

        (map-set oracles oracle-address {
            name: name,
            authorized: true,
            ratings-submitted: u0
        })

        (ok true)
    )
)

;; Revoke oracle authorization (only contract owner)
(define-public (revoke-oracle (oracle-address principal))
    (let
        (
            (oracle-data (unwrap! (map-get? oracles oracle-address) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)

        (map-set oracles oracle-address (merge oracle-data { authorized: false }))
        (ok true)
    )
)

;; Submit a rating (only authorized oracles)
(define-public (submit-rating (vendor principal) (rating uint) (comment (string-ascii 200)))
    (let
        (
            (oracle-data (unwrap! (map-get? oracles tx-sender) err-oracle-not-authorized))
            (vendor-data (unwrap! (map-get? vendors vendor) err-not-found))
            (current-rating-id (var-get rating-count))
        )
        ;; Validate oracle is authorized
        (asserts! (get authorized oracle-data) err-oracle-not-authorized)

        ;; Validate rating is in valid range (1-5)
        (asserts! (and (>= rating u1) (<= rating max-rating)) err-invalid-rating)

        ;; Validate vendor is active
        (asserts! (get active vendor-data) err-vendor-not-active)

        ;; Store rating
        (map-set ratings current-rating-id {
            vendor: vendor,
            oracle: tx-sender,
            rating: rating,
            comment: comment,
            timestamp: stacks-block-height
        })

        ;; Create index for vendor ratings
        (map-set vendor-rating-indices { vendor: vendor, rating-id: current-rating-id } true)

        ;; Update oracle stats
        (map-set oracles tx-sender
            (merge oracle-data { ratings-submitted: (+ (get ratings-submitted oracle-data) u1) })
        )

        ;; Update vendor reputation
        (let
            (
                (new-total-ratings (+ (get total-ratings vendor-data) u1))
                (current-reputation (get reputation-score vendor-data))
                ;; Calculate new reputation: weighted average
                ;; New reputation = (current * total + new_rating * weight * 100) / (total + weight)
                (new-reputation
                    (/
                        (+
                            (* current-reputation (get total-ratings vendor-data))
                            (* rating rating-weight u20)
                        )
                        (+ (get total-ratings vendor-data) rating-weight)
                    )
                )
            )

            (map-set vendors vendor (merge vendor-data {
                reputation-score: new-reputation,
                total-ratings: new-total-ratings
            }))
        )

        ;; Increment rating count
        (var-set rating-count (+ current-rating-id u1))

        (ok current-rating-id)
    )
)

;; Submit a service proposal
(define-public (submit-proposal (service-description (string-ascii 200)) (proposed-amount uint))
    (let
        (
            (vendor-data (unwrap! (map-get? vendors tx-sender) err-not-found))
            (proposal-id (var-get proposal-count))
        )
        ;; Validate vendor is active
        (asserts! (get active vendor-data) err-vendor-not-active)

        ;; Validate vendor meets minimum reputation threshold
        (asserts! (>= (get reputation-score vendor-data) min-reputation-threshold) err-insufficient-reputation)

        ;; Validate amount
        (asserts! (> proposed-amount u0) err-invalid-amount)

        ;; Create proposal
        (map-set service-proposals proposal-id {
            vendor: tx-sender,
            service-description: service-description,
            proposed-amount: proposed-amount,
            status: "pending",
            created-at: stacks-block-height
        })

        ;; Increment proposal count
        (var-set proposal-count (+ proposal-id u1))

        (ok proposal-id)
    )
)

;; Accept a proposal (contract owner or governance mechanism)
(define-public (accept-proposal (proposal-id uint))
    (let
        (
            (proposal-data (unwrap! (map-get? service-proposals proposal-id) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)

        (map-set service-proposals proposal-id (merge proposal-data { status: "accepted" }))
        (ok true)
    )
)

;; Reject a proposal
(define-public (reject-proposal (proposal-id uint))
    (let
        (
            (proposal-data (unwrap! (map-get? service-proposals proposal-id) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)

        (map-set service-proposals proposal-id (merge proposal-data { status: "rejected" }))
        (ok true)
    )
)

;; read only functions

;; Get vendor information
(define-read-only (get-vendor (vendor-address principal))
    (ok (map-get? vendors vendor-address))
)

;; Get oracle information
(define-read-only (get-oracle (oracle-address principal))
    (ok (map-get? oracles oracle-address))
)

;; Get rating by ID
(define-read-only (get-rating (rating-id uint))
    (ok (map-get? ratings rating-id))
)

;; Get proposal by ID
(define-read-only (get-proposal (proposal-id uint))
    (ok (map-get? service-proposals proposal-id))
)

;; Check if vendor is qualified (meets reputation threshold)
(define-read-only (is-vendor-qualified (vendor-address principal))
    (match (map-get? vendors vendor-address)
        vendor-data
            (ok (and
                (get active vendor-data)
                (>= (get reputation-score vendor-data) min-reputation-threshold)
            ))
        (ok false)
    )
)

;; Get total vendor count
(define-read-only (get-vendor-count)
    (ok (var-get vendor-count))
)

;; Get total rating count
(define-read-only (get-rating-count)
    (ok (var-get rating-count))
)

;; Get total proposal count
(define-read-only (get-proposal-count)
    (ok (var-get proposal-count))
)

;; Check if address is contract owner
(define-read-only (is-contract-owner (address principal))
    (ok (is-eq address contract-owner))
)

;; Get contract owner
(define-read-only (get-contract-owner)
    (ok contract-owner)
)
