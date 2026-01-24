(define-constant err-not-authorized (err u100))
(define-constant err-escrow-not-found (err u101))
(define-constant err-invalid-state (err u102))
(define-constant err-insufficient-payment (err u103))
(define-constant err-timeout-not-reached (err u104))
(define-constant err-already-voted (err u105))
(define-constant err-invalid-vote (err u106))
(define-constant err-same-principals (err u107))
(define-constant err-invalid-timeout (err u108))
(define-constant status-open "OPEN")
(define-constant status-active "ACTIVE")
(define-constant status-completed "COMPLETED")
(define-constant status-refunded "REFUNDED")
(define-constant status-disputed "DISPUTED")
(define-constant vote-release u1)
(define-constant vote-refund u2)
(define-data-var last-escrow-id uint u0)
(define-map escrows uint {
    buyer: principal,
    seller: principal,
    arbiter: principal,
    amount: uint,
    created-at: uint,
    timeout-height: uint,
    status: (string-ascii 20),
    balance: uint
})
(define-map disputes uint {
    votes-release: uint,
    votes-refund: uint,
    voters: (list 3 principal)
})
(define-private (is-valid-principal (p principal))
    (not (is-eq p tx-sender))
)
(define-private (get-escrow-data (id uint))
    (unwrap-panic (map-get? escrows id))
)
(define-read-only (get-last-escrow-id)
    (ok (var-get last-escrow-id))
)
(define-read-only (get-escrow-details (id uint))
    (ok (map-get? escrows id))
)
(define-read-only (get-dispute-details (id uint))
    (ok (map-get? disputes id))
)
(define-read-only (determine-resolution (release-votes uint) (refund-votes uint))
    (if (>= release-votes u2)
        (some vote-release)
        (if (>= refund-votes u2)
            (some vote-refund)
            none
        )
    )
)
(define-public (create-escrow (seller principal) (arbiter principal) (amount uint) (timeout-blocks uint))
    (let
        (
            (new-id (+ (var-get last-escrow-id) u1))
            (buyer tx-sender)
            (current-block block-height)
            (timeout (+ current-block timeout-blocks))
        )
        (asserts! (not (is-eq buyer seller)) err-same-principals)
        (asserts! (not (is-eq buyer arbiter)) err-same-principals)
        (asserts! (not (is-eq seller arbiter)) err-same-principals)
        (asserts! (> amount u0) err-insufficient-payment)
        (asserts! (> timeout-blocks u0) err-invalid-timeout)
        
        (try! (stx-transfer? amount buyer (as-contract tx-sender)))
        (map-set escrows new-id {
            buyer: buyer,
            seller: seller,
            arbiter: arbiter,
            amount: amount,
            created-at: current-block,
            timeout-height: timeout,
            status: status-active,
            balance: amount
        })
        (var-set last-escrow-id new-id)
        (ok new-id)
    )
)
(define-public (confirm-delivery (id uint))
    (let
        (
            (escrow (unwrap! (map-get? escrows id) err-escrow-not-found))
            (caller tx-sender)
        )
        (asserts! (is-eq (get buyer escrow) caller) err-not-authorized)
        (asserts! (is-eq (get status escrow) status-active) err-invalid-state)
        (try! (as-contract (stx-transfer? (get balance escrow) tx-sender (get seller escrow))))
        (map-set escrows id (merge escrow {
            status: status-completed,
            balance: u0
        }))
        (ok true)
    )
)
(define-public (claim-timeout (id uint))
    (let
        (
            (escrow (unwrap! (map-get? escrows id) err-escrow-not-found))
        )
        (asserts! (>= block-height (get timeout-height escrow)) err-timeout-not-reached)
        (asserts! (is-eq (get status escrow) status-active) err-invalid-state)
        
        (try! (as-contract (stx-transfer? (get balance escrow) tx-sender (get seller escrow))))
        (map-set escrows id (merge escrow {
            status: status-completed,
            balance: u0
        }))
        (ok true)
    )
)
(define-public (request-refund (id uint))
    (let
        (
            (escrow (unwrap! (map-get? escrows id) err-escrow-not-found))
            (caller tx-sender)
        )
        (asserts! (is-eq (get buyer escrow) caller) err-not-authorized)
        
        (if (is-eq (get status escrow) status-active)
            (begin
                (map-set escrows id (merge escrow { status: status-disputed }))
                (map-set disputes id {
                    votes-release: u0,
                    votes-refund: u0,
                    voters: (list)
                })
                (ok true)
            )
            (err err-invalid-state)
        )
    )
)
(define-public (vote-on-dispute (id uint) (vote-action uint))
    (let
        (
            (escrow (unwrap! (map-get? escrows id) err-escrow-not-found))
            (caller tx-sender)
            (dispute (unwrap! (map-get? disputes id) err-invalid-state))
            (current-voters (get voters dispute))
        )
        (asserts! (is-eq (get status escrow) status-disputed) err-invalid-state)
        (asserts! 
            (or
                (is-eq caller (get buyer escrow))
                (is-eq caller (get seller escrow))
                (is-eq caller (get arbiter escrow))
            )
            err-not-authorized
        )
        (asserts! (is-none (index-of current-voters caller)) err-already-voted)
        (asserts! (or (is-eq vote-action vote-release) (is-eq vote-action vote-refund)) err-invalid-vote)
        (let
            (
                (new-release-votes (+ (get votes-release dispute) (if (is-eq vote-action vote-release) u1 u0)))
                (new-refund-votes (+ (get votes-refund dispute) (if (is-eq vote-action vote-refund) u1 u0)))
                (new-voters (unwrap! (as-max-len? (append current-voters caller) u3) err-invalid-state))
            )
            
            (map-set disputes id {
                votes-release: new-release-votes,
                votes-refund: new-refund-votes,
                voters: new-voters
            })
            (match (determine-resolution new-release-votes new-refund-votes)
                resolution
                (begin
                    (if (is-eq resolution vote-release)
                        (try! (as-contract (stx-transfer? (get balance escrow) tx-sender (get seller escrow))))
                        (try! (as-contract (stx-transfer? (get balance escrow) tx-sender (get buyer escrow))))
                    )
                    (map-set escrows id (merge escrow {
                        status: (if (is-eq resolution vote-release) status-completed status-refunded),
                        balance: u0
                    }))
                    (ok true)
                )
                (ok false)
            )
        )
    )
)
(define-public (add-funds (id uint) (amount uint))
    (let
        (
            (escrow (unwrap! (map-get? escrows id) err-escrow-not-found))
        )
        (asserts! (> amount u0) err-insufficient-payment)
        (asserts! (is-eq (get status escrow) status-active) err-invalid-state)
        
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
        (map-set escrows id (merge escrow {
            balance: (+ (get balance escrow) amount)
        }))
        (ok true)
    )
)
(define-read-only (get-balance)
    (stx-get-balance (as-contract tx-sender))
)
(define-read-only (can-vote (id uint) (user principal))
    (let
        (
            (escrow (unwrap! (map-get? escrows id) err-escrow-not-found))
            (dispute (map-get? disputes id))
        )
        (if (is-some dispute)
            (and
                (or
                    (is-eq user (get buyer escrow))
                    (is-eq user (get seller escrow))
                    (is-eq user (get arbiter escrow))
                )
                (is-none (index-of (get voters (unwrap-panic dispute)) user))
            )
            false
        )
    )
)
(define-read-only (is-escrow-expired (id uint))
    (let
        (
            (escrow (unwrap! (map-get? escrows id) err-escrow-not-found))
        )
        (ok (>= block-height (get timeout-height escrow)))
    )
)