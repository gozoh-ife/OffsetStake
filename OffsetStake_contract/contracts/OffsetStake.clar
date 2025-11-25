;; title: OffsetStake
;; version: 1.0.0
;; summary: Carbon credit staking protocol for yield generation with environmental impact tracking
;; description: Allows users to stake carbon credits to earn yields while maintaining
;; verifiable on-chain records of environmental impact commitments

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-insufficient-balance (err u102))
(define-constant err-already-staked (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-no-stake-found (err u105))
(define-constant err-stake-locked (err u106))
(define-constant err-invalid-lock-period (err u107))

;; Minimum stake amount (in carbon credit tokens)
(define-constant min-stake-amount u100)

;; Base yield rate (in basis points, 500 = 5%)
(define-constant base-yield-rate u500)

;; Lock periods in blocks
(define-constant lock-period-short u1440)    ;; ~10 days
(define-constant lock-period-medium u4320)   ;; ~30 days
(define-constant lock-period-long u8640)     ;; ~60 days

;; data vars
(define-data-var total-staked uint u0)
(define-data-var total-carbon-offset uint u0)
(define-data-var protocol-active bool true)

;; data maps

;; Stake information for each user
(define-map stakes
    principal
    {
        amount: uint,
        staked-at: uint,
        lock-period: uint,
        last-claim: uint,
        carbon-offset: uint
    }
)

;; Environmental impact tracking per user
(define-map impact-records
    principal
    {
        total-offset: uint,
        commitment-level: uint,
        verified: bool
    }
)

;; Yield multipliers based on lock period
(define-map lock-multipliers
    uint
    uint
)

;; Initialize lock multipliers
(map-set lock-multipliers lock-period-short u100)  ;; 1x multiplier (100%)
(map-set lock-multipliers lock-period-medium u150) ;; 1.5x multiplier
(map-set lock-multipliers lock-period-long u200)   ;; 2x multiplier

;; read only functions

;; Get stake information for a user
(define-read-only (get-stake (user principal))
    (ok (map-get? stakes user))
)

;; Get impact record for a user
(define-read-only (get-impact-record (user principal))
    (ok (map-get? impact-records user))
)

;; Get total staked amount across all users
(define-read-only (get-total-staked)
    (ok (var-get total-staked))
)

;; Get total carbon offset
(define-read-only (get-total-carbon-offset)
    (ok (var-get total-carbon-offset))
)

;; Calculate pending yield for a user
(define-read-only (calculate-pending-yield (user principal))
    (match (map-get? stakes user)
        stake-info
        (let
            (
                (blocks-passed (- stacks-block-height (get last-claim stake-info)))
                (stake-amount (get amount stake-info))
                (lock-period (get lock-period stake-info))
                (multiplier (default-to u100 (map-get? lock-multipliers lock-period)))
                ;; Yield calculation: (amount * blocks * rate * multiplier) / (10000 * 100)
                (yield-amount (/ (* (* (* stake-amount blocks-passed) base-yield-rate) multiplier) u1000000))
            )
            (ok yield-amount)
        )
        err-no-stake-found
    )
)

;; Check if stake is locked
(define-read-only (is-stake-locked (user principal))
    (match (map-get? stakes user)
        stake-info
        (let
            (
                (lock-end (+ (get staked-at stake-info) (get lock-period stake-info)))
            )
            (ok (< stacks-block-height lock-end))
        )
        err-no-stake-found
    )
)

;; Get protocol status
(define-read-only (get-protocol-status)
    (ok (var-get protocol-active))
)

;; public functions

;; Stake carbon credits with specified lock period
(define-public (stake (amount uint) (lock-period uint))
    (let
        (
            (staker tx-sender)
            (existing-stake (map-get? stakes staker))
        )
        ;; Validations
        (asserts! (var-get protocol-active) err-owner-only)
        (asserts! (>= amount min-stake-amount) err-invalid-amount)
        (asserts! (is-none existing-stake) err-already-staked)
        (asserts! (or (is-eq lock-period lock-period-short)
                      (or (is-eq lock-period lock-period-medium)
                          (is-eq lock-period lock-period-long)))
                  err-invalid-lock-period)

        ;; Create stake record
        (map-set stakes staker {
            amount: amount,
            staked-at: stacks-block-height,
            lock-period: lock-period,
            last-claim: stacks-block-height,
            carbon-offset: amount
        })

        ;; Update or create impact record
        (match (map-get? impact-records staker)
            existing-impact
            (map-set impact-records staker {
                total-offset: (+ (get total-offset existing-impact) amount),
                commitment-level: (get commitment-level existing-impact),
                verified: (get verified existing-impact)
            })
            (map-set impact-records staker {
                total-offset: amount,
                commitment-level: u1,
                verified: false
            })
        )

        ;; Update global counters
        (var-set total-staked (+ (var-get total-staked) amount))
        (var-set total-carbon-offset (+ (var-get total-carbon-offset) amount))

        (ok true)
    )
)

;; Claim accumulated yield
(define-public (claim-yield)
    (let
        (
            (claimer tx-sender)
            (stake-info (unwrap! (map-get? stakes claimer) err-no-stake-found))
            (pending-yield (try! (calculate-pending-yield claimer)))
        )
        ;; Update last claim timestamp
        (map-set stakes claimer
            (merge stake-info { last-claim: stacks-block-height })
        )
        (ok pending-yield)
    )
)

;; Unstake carbon credits (only after lock period)
(define-public (unstake)
    (let
        (
            (unstaker tx-sender)
        )
        (match (map-get? stakes unstaker)
            stake-info
            (let
                (
                    (stake-amount (get amount stake-info))
                    (lock-end (+ (get staked-at stake-info) (get lock-period stake-info)))
                )
                ;; Check if lock period has passed
                (asserts! (>= stacks-block-height lock-end) err-stake-locked)

                ;; Claim any pending yield first
                (try! (claim-yield))

                ;; Remove stake
                (map-delete stakes unstaker)

                ;; Update global counter
                (var-set total-staked (- (var-get total-staked) stake-amount))

                (ok stake-amount)
            )
            err-no-stake-found
        )
    )
)

;; Increase stake amount (extends environmental commitment)
(define-public (increase-stake (additional-amount uint))
    (let
        (
            (staker tx-sender)
        )
        (asserts! (>= additional-amount min-stake-amount) err-invalid-amount)

        (match (map-get? stakes staker)
            stake-info
            (let
                (
                    (new-amount (+ (get amount stake-info) additional-amount))
                    (new-offset (+ (get carbon-offset stake-info) additional-amount))
                )
                ;; Update stake
                (map-set stakes staker
                    (merge stake-info {
                        amount: new-amount,
                        carbon-offset: new-offset
                    })
                )

                ;; Update impact record
                (match (map-get? impact-records staker)
                    impact
                    (map-set impact-records staker
                        (merge impact {
                            total-offset: (+ (get total-offset impact) additional-amount)
                        })
                    )
                    false ;; Should not happen as stake exists
                )

                ;; Update global counters
                (var-set total-staked (+ (var-get total-staked) additional-amount))
                (var-set total-carbon-offset (+ (var-get total-carbon-offset) additional-amount))

                (ok new-amount)
            )
            err-no-stake-found
        )
    )
)

;; Verify environmental impact commitment (owner only)
(define-public (verify-impact (user principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)

        (match (map-get? impact-records user)
            impact
            (begin
                (map-set impact-records user
                    (merge impact { verified: true })
                )
                (ok true)
            )
            err-not-found
        )
    )
)

;; Update commitment level (owner only)
(define-public (update-commitment-level (user principal) (new-level uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) (err err-owner-only))

        (match (map-get? impact-records user)
            impact
            (begin
                (map-set impact-records user
                    (merge impact { commitment-level: new-level })
                )
                (ok true)
            )
            (err err-not-found)
        )
    )
)

;; Toggle protocol active status (owner only)
(define-public (toggle-protocol)
    (begin
        (asserts! (is-eq tx-sender contract-owner) (err err-owner-only))
        (var-set protocol-active (not (var-get protocol-active)))
        (ok (var-get protocol-active))
    )
)
