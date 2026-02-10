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
(define-constant milestone-status-pending "PENDING")
(define-constant milestone-status-approved "APPROVED")
(define-constant milestone-status-rejected "REJECTED")
(define-constant milestone-status-completed "COMPLETED")
(define-constant err-milestone-not-found (err u109))
(define-constant err-invalid-milestone-count (err u110))
(define-constant err-milestone-already-completed (err u111))
(define-constant err-not-milestone-escrow (err u112))
(define-constant err-arbiter-already-exists (err u113))
(define-constant max-milestones u20)
(define-data-var last-escrow-id uint u0)
(define-map escrows
    uint
    {
        buyer: principal,
        seller: principal,
        arbiter: principal,
        amount: uint,
        created-at: uint,
        timeout-height: uint,
        status: (string-ascii 20),
        balance: uint,
    }
)
(define-map disputes
    uint
    {
        votes-release: uint,
        votes-refund: uint,
        voters: (list 3 principal),
    }
)
(define-data-var last-milestone-id uint u0)
(define-map milestones
    uint
    {
        escrow-id: uint,
        description: (string-ascii 256),
        amount: uint,
        status: (string-ascii 20),
        approved-by: (optional principal),
        completed-at: (optional uint),
    }
)
(define-map escrow-milestones
    uint
    {
        milestone-ids: (list 20 uint),
        total-milestones: uint,
        completed-count: uint,
        released-amount: uint,
    }
)
(define-map arbiter-change-votes
    uint
    {
        buyer-nominee: (optional principal),
        seller-nominee: (optional principal),
    }
)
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
(define-read-only (determine-resolution
        (release-votes uint)
        (refund-votes uint)
    )
    (if (>= release-votes u2)
        (some vote-release)
        (if (>= refund-votes u2)
            (some vote-refund)
            none
        )
    )
)
(define-read-only (get-milestone-details (milestone-id uint))
    (ok (map-get? milestones milestone-id))
)
(define-read-only (get-escrow-milestones (escrow-id uint))
    (ok (map-get? escrow-milestones escrow-id))
)
(define-read-only (get-milestone-progress (escrow-id uint))
    (let ((milestone-data (map-get? escrow-milestones escrow-id)))
        (if (is-some milestone-data)
            (let (
                    (data (unwrap-panic milestone-data))
                    (total (get total-milestones data))
                    (completed (get completed-count data))
                )
                (ok {
                    total: total,
                    completed: completed,
                    percentage: (if (> total u0)
                        (/ (* completed u100) total)
                        u0
                    ),
                })
            )
            (ok {
                total: u0,
                completed: u0,
                percentage: u0,
            })
        )
    )
)
(define-read-only (is-milestone-based (escrow-id uint))
    (is-some (map-get? escrow-milestones escrow-id))
)
(define-public (create-escrow
        (seller principal)
        (arbiter principal)
        (amount uint)
        (timeout-blocks uint)
    )
    (let (
            (new-id (+ (var-get last-escrow-id) u1))
            (buyer tx-sender)
            (current-block stacks-block-height)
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
            balance: amount,
        })
        (var-set last-escrow-id new-id)
        (ok new-id)
    )
)
(define-public (confirm-delivery (id uint))
    (let (
            (escrow (unwrap! (map-get? escrows id) err-escrow-not-found))
            (caller tx-sender)
        )
        (asserts! (is-eq (get buyer escrow) caller) err-not-authorized)
        (asserts! (is-eq (get status escrow) status-active) err-invalid-state)
        (try! (as-contract (stx-transfer? (get balance escrow) tx-sender (get seller escrow))))
        (map-set escrows id
            (merge escrow {
                status: status-completed,
                balance: u0,
            })
        )
        (ok true)
    )
)
(define-public (claim-timeout (id uint))
    (let ((escrow (unwrap! (map-get? escrows id) err-escrow-not-found)))
        (asserts! (>= stacks-block-height (get timeout-height escrow))
            err-timeout-not-reached
        )
        (asserts! (is-eq (get status escrow) status-active) err-invalid-state)

        (try! (as-contract (stx-transfer? (get balance escrow) tx-sender (get seller escrow))))
        (map-set escrows id
            (merge escrow {
                status: status-completed,
                balance: u0,
            })
        )
        (ok true)
    )
)
(define-public (request-refund (id uint))
    (let (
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
                    voters: (list),
                })
                (ok true)
            )
            err-invalid-state
        )
    )
)
(define-public (vote-on-dispute
        (id uint)
        (vote-action uint)
    )
    (let (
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
        (asserts!
            (or (is-eq vote-action vote-release) (is-eq vote-action vote-refund))
            err-invalid-vote
        )
        (let (
                (new-release-votes (+ (get votes-release dispute)
                    (if (is-eq vote-action vote-release)
                        u1
                        u0
                    )))
                (new-refund-votes (+ (get votes-refund dispute)
                    (if (is-eq vote-action vote-refund)
                        u1
                        u0
                    )))
                (new-voters (unwrap! (as-max-len? (append current-voters caller) u3)
                    err-invalid-state
                ))
            )
            (map-set disputes id {
                votes-release: new-release-votes,
                votes-refund: new-refund-votes,
                voters: new-voters,
            })
            (match (determine-resolution new-release-votes new-refund-votes)
                resolution (begin
                    (if (is-eq resolution vote-release)
                        (try! (as-contract (stx-transfer? (get balance escrow) tx-sender
                            (get seller escrow)
                        )))
                        (try! (as-contract (stx-transfer? (get balance escrow) tx-sender
                            (get buyer escrow)
                        )))
                    )
                    (map-set escrows id
                        (merge escrow {
                            status: (if (is-eq resolution vote-release)
                                status-completed
                                status-refunded
                            ),
                            balance: u0,
                        })
                    )
                    (ok true)
                )
                (ok false)
            )
        )
    )
)
(define-public (add-funds
        (id uint)
        (amount uint)
    )
    (let ((escrow (unwrap! (map-get? escrows id) err-escrow-not-found)))
        (asserts! (> amount u0) err-insufficient-payment)
        (asserts! (is-eq (get status escrow) status-active) err-invalid-state)

        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
        (map-set escrows id
            (merge escrow { balance: (+ (get balance escrow) amount) })
        )
        (ok true)
    )
)
(define-read-only (get-balance)
    (stx-get-balance (as-contract tx-sender))
)
(define-read-only (can-vote
        (id uint)
        (user principal)
    )
    (let (
            (escrow (unwrap-panic (map-get? escrows id)))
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
    (let ((escrow (unwrap! (map-get? escrows id) err-escrow-not-found)))
        (ok (>= stacks-block-height (get timeout-height escrow)))
    )
)
(define-public (create-milestone-escrow
        (seller principal)
        (arbiter principal)
        (milestone-descriptions (list 20 (string-ascii 256)))
        (milestone-amounts (list 20 uint))
        (timeout-blocks uint)
    )
    (let (
            (new-escrow-id (+ (var-get last-escrow-id) u1))
            (buyer tx-sender)
            (current-block stacks-block-height)
            (timeout (+ current-block timeout-blocks))
            (milestone-count (len milestone-descriptions))
            (total-amount (fold + milestone-amounts u0))
        )
        (asserts! (not (is-eq buyer seller)) err-same-principals)
        (asserts! (not (is-eq buyer arbiter)) err-same-principals)
        (asserts! (not (is-eq seller arbiter)) err-same-principals)
        (asserts! (> milestone-count u0) err-invalid-milestone-count)
        (asserts! (<= milestone-count max-milestones) err-invalid-milestone-count)
        (asserts! (is-eq milestone-count (len milestone-amounts))
            err-invalid-milestone-count
        )
        (asserts! (> total-amount u0) err-insufficient-payment)
        (asserts! (> timeout-blocks u0) err-invalid-timeout)
        (try! (stx-transfer? total-amount buyer (as-contract tx-sender)))
        (map-set escrows new-escrow-id {
            buyer: buyer,
            seller: seller,
            arbiter: arbiter,
            amount: total-amount,
            created-at: current-block,
            timeout-height: timeout,
            status: status-active,
            balance: total-amount,
        })
        (var-set last-escrow-id new-escrow-id)
        (let ((milestone-ids (create-milestones-for-escrow new-escrow-id milestone-descriptions
                milestone-amounts
            )))
            (map-set escrow-milestones new-escrow-id {
                milestone-ids: milestone-ids,
                total-milestones: milestone-count,
                completed-count: u0,
                released-amount: u0,
            })
            (ok new-escrow-id)
        )
    )
)
(define-private (create-milestones-for-escrow
        (escrow-id uint)
        (descriptions (list 20 (string-ascii 256)))
        (amounts (list 20 uint))
    )
    (fold create-single-milestone (zip descriptions amounts) (list))
)
(define-private (create-single-milestone
        (data {
            description: (string-ascii 256),
            amount: uint,
        })
        (acc (list 20 uint))
    )
    (let ((new-milestone-id (+ (var-get last-milestone-id) u1)))
        (map-set milestones new-milestone-id {
            escrow-id: u0,
            description: (get description data),
            amount: (get amount data),
            status: milestone-status-pending,
            approved-by: none,
            completed-at: none,
        })
        (var-set last-milestone-id new-milestone-id)
        (unwrap-panic (as-max-len? (append acc new-milestone-id) u20))
    )
)
(define-private (zip
        (list-a (list 20 (string-ascii 256)))
        (list-b (list 20 uint))
    )
    (map make-tuple list-a list-b)
)
(define-private (make-tuple
        (a (string-ascii 256))
        (b uint)
    )
    {
        description: a,
        amount: b,
    }
)
(define-public (approve-milestone
        (escrow-id uint)
        (milestone-id uint)
    )
    (let (
            (escrow (unwrap! (map-get? escrows escrow-id) err-escrow-not-found))
            (milestone (unwrap! (map-get? milestones milestone-id) err-milestone-not-found))
            (milestone-data (unwrap! (map-get? escrow-milestones escrow-id)
                err-not-milestone-escrow
            ))
            (caller tx-sender)
        )
        (asserts! (is-eq (get buyer escrow) caller) err-not-authorized)
        (asserts! (is-eq (get status escrow) status-active) err-invalid-state)
        (asserts! (is-eq (get status milestone) milestone-status-pending)
            err-invalid-state
        )
        (try! (as-contract (stx-transfer? (get amount milestone) tx-sender (get seller escrow))))
        (map-set milestones milestone-id
            (merge milestone {
                status: milestone-status-completed,
                approved-by: (some caller),
                completed-at: (some stacks-block-height),
            })
        )
        (map-set escrow-milestones escrow-id
            (merge milestone-data {
                completed-count: (+ (get completed-count milestone-data) u1),
                released-amount: (+ (get released-amount milestone-data) (get amount milestone)),
            })
        )
        (map-set escrows escrow-id
            (merge escrow { balance: (- (get balance escrow) (get amount milestone)) })
        )
        (ok true)
    )
)
(define-public (request-milestone-revision
        (escrow-id uint)
        (milestone-id uint)
    )
    (let (
            (escrow (unwrap! (map-get? escrows escrow-id) err-escrow-not-found))
            (milestone (unwrap! (map-get? milestones milestone-id) err-milestone-not-found))
            (caller tx-sender)
        )
        (asserts! (is-eq (get buyer escrow) caller) err-not-authorized)
        (asserts! (is-eq (get status escrow) status-active) err-invalid-state)
        (asserts! (is-eq (get status milestone) milestone-status-pending)
            err-invalid-state
        )
        (map-set milestones milestone-id
            (merge milestone { status: milestone-status-rejected })
        )
        (ok true)
    )
)
(define-public (arbiter-approve-milestone
        (escrow-id uint)
        (milestone-id uint)
    )
    (let (
            (escrow (unwrap! (map-get? escrows escrow-id) err-escrow-not-found))
            (milestone (unwrap! (map-get? milestones milestone-id) err-milestone-not-found))
            (milestone-data (unwrap! (map-get? escrow-milestones escrow-id)
                err-not-milestone-escrow
            ))
            (caller tx-sender)
        )
        (asserts! (is-eq (get arbiter escrow) caller) err-not-authorized)
        (asserts! (is-eq (get status escrow) status-active) err-invalid-state)
        (asserts!
            (or
                (is-eq (get status milestone) milestone-status-pending)
                (is-eq (get status milestone) milestone-status-rejected)
            )
            err-invalid-state
        )
        (try! (as-contract (stx-transfer? (get amount milestone) tx-sender (get seller escrow))))
        (map-set milestones milestone-id
            (merge milestone {
                status: milestone-status-completed,
                approved-by: (some caller),
                completed-at: (some stacks-block-height),
            })
        )
        (map-set escrow-milestones escrow-id
            (merge milestone-data {
                completed-count: (+ (get completed-count milestone-data) u1),
                released-amount: (+ (get released-amount milestone-data) (get amount milestone)),
            })
        )
        (map-set escrows escrow-id
            (merge escrow { balance: (- (get balance escrow) (get amount milestone)) })
        )
        (ok true)
    )
)

(define-public (nominate-new-arbiter
        (escrow-id uint)
        (new-arbiter principal)
    )
    (let (
            (escrow (unwrap! (map-get? escrows escrow-id) err-escrow-not-found))
            (caller tx-sender)
            (current-votes (default-to {
                buyer-nominee: none,
                seller-nominee: none,
            }
                (map-get? arbiter-change-votes escrow-id)
            ))
            (is-buyer (is-eq caller (get buyer escrow)))
            (is-seller (is-eq caller (get seller escrow)))
        )
        ;; Authorization: Must be buyer or seller
        (asserts! (or is-buyer is-seller) err-not-authorized)

        ;; Validation: Escrow must not be completed/refunded
        (asserts!
            (or
                (is-eq (get status escrow) status-active)
                (is-eq (get status escrow) status-disputed)
            )
            err-invalid-state
        )

        ;; Validation: New arbiter cannot be existing party
        (asserts!
            (and
                (not (is-eq new-arbiter (get buyer escrow)))
                (not (is-eq new-arbiter (get seller escrow)))
                (not (is-eq new-arbiter (get arbiter escrow)))
            )
            err-arbiter-already-exists
        )

        ;; Update votes
        (let ((updated-votes (merge current-votes {
                buyer-nominee: (if is-buyer
                    (some new-arbiter)
                    (get buyer-nominee current-votes)
                ),
                seller-nominee: (if is-seller
                    (some new-arbiter)
                    (get seller-nominee current-votes)
                ),
            })))
            (map-set arbiter-change-votes escrow-id updated-votes)

            ;; Check for consensus
            (match (get buyer-nominee updated-votes)
                buyer-candidate
                (match (get seller-nominee updated-votes)
                    seller-candidate
                    (if (is-eq buyer-candidate seller-candidate)
                        (begin
                            ;; Consensus reached: Update arbiter
                            (map-set escrows escrow-id
                                (merge escrow { arbiter: buyer-candidate })
                            )
                            ;; Clear votes
                            (map-delete arbiter-change-votes escrow-id)
                            (ok true)
                        )
                        (ok true) ;; Vote recorded, no consensus yet
                    )
                    (ok true) ;; Seller hasn't voted yet
                )
                (ok true) ;; Buyer hasn't voted yet
            )
        )
    )
)
