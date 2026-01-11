;; StreamShift - Temporal Prediction Market Protocol
;; A simplified implementation of core prediction market functionality

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-insufficient-balance (err u103))
(define-constant err-market-closed (err u104))
(define-constant err-market-not-resolved (err u105))
(define-constant err-invalid-amount (err u106))
(define-constant err-unauthorized (err u107))

;; Data Variables
(define-data-var market-counter uint u0)
(define-data-var protocol-fee-percent uint u2) ;; 2% fee

;; Market Status
(define-constant status-active u1)
(define-constant status-closed u2)
(define-constant status-resolved u3)

;; Data Maps
(define-map markets
    uint
    {
        creator: principal,
        title: (string-ascii 256),
        description: (string-ascii 512),
        total-yes-stake: uint,
        total-no-stake: uint,
        status: uint,
        resolution: (optional bool),
        created-at: uint,
        closes-at: uint,
        resolved-at: (optional uint)
    }
)

(define-map user-positions
    {market-id: uint, user: principal}
    {
        yes-stake: uint,
        no-stake: uint,
        stake-timestamp: uint,
        claimed: bool
    }
)

(define-map user-reputation
    principal
    {
        total-predictions: uint,
        correct-predictions: uint,
        accuracy-score: uint ;; basis points (0-10000)
    }
)

;; Read-only functions
(define-read-only (get-market (market-id uint))
    (map-get? markets market-id)
)

(define-read-only (get-user-position (market-id uint) (user principal))
    (map-get? user-positions {market-id: market-id, user: user})
)

(define-read-only (get-user-reputation (user principal))
    (default-to 
        {total-predictions: u0, correct-predictions: u0, accuracy-score: u5000}
        (map-get? user-reputation user)
    )
)

(define-read-only (calculate-probability (market-id uint))
    (let
        (
            (market (unwrap! (get-market market-id) (err err-not-found)))
            (yes-stake (get total-yes-stake market))
            (no-stake (get total-no-stake market))
            (total-stake (+ yes-stake no-stake))
        )
        (if (is-eq total-stake u0)
            (ok u5000) ;; 50% if no stakes
            (ok (/ (* yes-stake u10000) total-stake))
        )
    )
)

(define-read-only (calculate-potential-payout (market-id uint) (user principal))
    (let
        (
            (market (unwrap! (get-market market-id) (err err-not-found)))
            (position (unwrap! (get-user-position market-id user) (err err-not-found)))
            (resolution (unwrap! (get resolution market) (err err-market-not-resolved)))
            (yes-stake (get yes-stake position))
            (no-stake (get no-stake position))
            (total-yes (get total-yes-stake market))
            (total-no (get total-no-stake market))
        )
        (if resolution
            ;; If market resolved YES
            (if (> yes-stake u0)
                (ok (+ yes-stake (/ (* no-stake (get total-no-stake market)) total-yes)))
                (ok u0)
            )
            ;; If market resolved NO
            (if (> no-stake u0)
                (ok (+ no-stake (/ (* yes-stake (get total-yes-stake market)) total-no)))
                (ok u0)
            )
        )
    )
)

;; Public functions
(define-public (create-market (title (string-ascii 256)) (description (string-ascii 512)) (duration uint))
    (let
        (
            (market-id (+ (var-get market-counter) u1))
            (current-time block-height)
        )
        (asserts! (> duration u0) err-invalid-amount)
        
        (map-set markets market-id
            {
                creator: tx-sender,
                title: title,
                description: description,
                total-yes-stake: u0,
                total-no-stake: u0,
                status: status-active,
                resolution: none,
                created-at: current-time,
                closes-at: (+ current-time duration),
                resolved-at: none
            }
        )
        
        (var-set market-counter market-id)
        (ok market-id)
    )
)

(define-public (stake-yes (market-id uint) (amount uint))
    (let
        (
            (market (unwrap! (get-market market-id) err-not-found))
            (current-position (default-to 
                {yes-stake: u0, no-stake: u0, stake-timestamp: block-height, claimed: false}
                (get-user-position market-id tx-sender)
            ))
        )
        (asserts! (is-eq (get status market) status-active) err-market-closed)
        (asserts! (< block-height (get closes-at market)) err-market-closed)
        (asserts! (> amount u0) err-invalid-amount)
        
        ;; Update market
        (map-set markets market-id
            (merge market {total-yes-stake: (+ (get total-yes-stake market) amount)})
        )
        
        ;; Update user position
        (map-set user-positions {market-id: market-id, user: tx-sender}
            (merge current-position {
                yes-stake: (+ (get yes-stake current-position) amount),
                stake-timestamp: block-height
            })
        )
        
        (ok true)
    )
)

(define-public (stake-no (market-id uint) (amount uint))
    (let
        (
            (market (unwrap! (get-market market-id) err-not-found))
            (current-position (default-to 
                {yes-stake: u0, no-stake: u0, stake-timestamp: block-height, claimed: false}
                (get-user-position market-id tx-sender)
            ))
        )
        (asserts! (is-eq (get status market) status-active) err-market-closed)
        (asserts! (< block-height (get closes-at market)) err-market-closed)
        (asserts! (> amount u0) err-invalid-amount)
        
        ;; Update market
        (map-set markets market-id
            (merge market {total-no-stake: (+ (get total-no-stake market) amount)})
        )
        
        ;; Update user position
        (map-set user-positions {market-id: market-id, user: tx-sender}
            (merge current-position {
                no-stake: (+ (get no-stake current-position) amount),
                stake-timestamp: block-height
            })
        )
        
        (ok true)
    )
)

(define-public (close-market (market-id uint))
    (let
        (
            (market (unwrap! (get-market market-id) err-not-found))
        )
        (asserts! (or 
            (is-eq tx-sender (get creator market))
            (is-eq tx-sender contract-owner)
        ) err-unauthorized)
        (asserts! (is-eq (get status market) status-active) err-market-closed)
        
        (map-set markets market-id
            (merge market {status: status-closed})
        )
        
        (ok true)
    )
)

(define-public (resolve-market (market-id uint) (outcome bool))
    (let
        (
            (market (unwrap! (get-market market-id) err-not-found))
        )
        (asserts! (or 
            (is-eq tx-sender (get creator market))
            (is-eq tx-sender contract-owner)
        ) err-unauthorized)
        (asserts! (is-eq (get status market) status-closed) err-market-closed)
        
        (map-set markets market-id
            (merge market {
                status: status-resolved,
                resolution: (some outcome),
                resolved-at: (some block-height)
            })
        )
        
        (ok true)
    )
)

(define-public (claim-winnings (market-id uint))
    (let
        (
            (market (unwrap! (get-market market-id) err-not-found))
            (position (unwrap! (get-user-position market-id tx-sender) err-not-found))
            (resolution (unwrap! (get resolution market) err-market-not-resolved))
        )
        (asserts! (is-eq (get status market) status-resolved) err-market-not-resolved)
        (asserts! (not (get claimed position)) err-already-exists)
        
        (let
            (
                (payout (unwrap! (calculate-potential-payout market-id tx-sender) err-not-found))
            )
            ;; Mark as claimed
            (map-set user-positions {market-id: market-id, user: tx-sender}
                (merge position {claimed: true})
            )
            
            ;; Update reputation
            (update-user-reputation tx-sender resolution 
                (get yes-stake position) (get no-stake position))
            
            (ok payout)
        )
    )
)

;; Private functions
(define-private (update-user-reputation (user principal) (outcome bool) (yes-stake uint) (no-stake uint))
    (let
        (
            (current-rep (get-user-reputation user))
            (was-correct (or 
                (and outcome (> yes-stake u0))
                (and (not outcome) (> no-stake u0))
            ))
            (new-total (+ (get total-predictions current-rep) u1))
            (new-correct (if was-correct 
                (+ (get correct-predictions current-rep) u1)
                (get correct-predictions current-rep)
            ))
            (new-accuracy (/ (* new-correct u10000) new-total))
        )
        (map-set user-reputation user
            {
                total-predictions: new-total,
                correct-predictions: new-correct,
                accuracy-score: new-accuracy
            }
        )
    )
)

;; Admin functions
(define-public (set-protocol-fee (new-fee uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-fee u1000) err-invalid-amount) ;; Max 10%
        (var-set protocol-fee-percent new-fee)
        (ok true)
    )
)