;; Foreign Exchange Smart Contract
;; Manages currency exchange rates, trade execution, and settlement coordination

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-invalid-currency (err u101))
(define-constant err-insufficient-funds (err u102))
(define-constant err-trade-not-found (err u103))
(define-constant err-trade-already-settled (err u104))

;; Data Variables
(define-data-var trade-counter uint u0)

;; Data Maps
(define-map exchange-rates 
    { currency-pair: (string-ascii 6) }
    { rate: uint, last-updated: uint, volatility: uint }
)

(define-map trades
    { trade-id: uint }
    { 
        trader: principal,
        from-currency: (string-ascii 3),
        to-currency: (string-ascii 3),
        amount: uint,
        rate: uint,
        status: (string-ascii 10),
        timestamp: uint,
        settlement-date: uint
    }
)

(define-map user-balances
    { user: principal, currency: (string-ascii 3) }
    { balance: uint }
)

;; Public Functions
(define-public (set-exchange-rate (currency-pair (string-ascii 6)) (rate uint) (volatility uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (ok (map-set exchange-rates
            { currency-pair: currency-pair }
            { rate: rate, last-updated: stacks-block-height, volatility: volatility }
        ))
    )
)

(define-public (execute-trade (from-currency (string-ascii 3)) (to-currency (string-ascii 3)) (amount uint))
    (let
        (
            (trade-id (+ (var-get trade-counter) u1))
            (currency-pair (concat from-currency to-currency))
            (rate-data (unwrap! (map-get? exchange-rates { currency-pair: currency-pair }) err-invalid-currency))
            (user-balance (default-to u0 (get balance (map-get? user-balances { user: tx-sender, currency: from-currency }))))
        )
        (asserts! (>= user-balance amount) err-insufficient-funds)
        
        ;; Update user balance
        (map-set user-balances
            { user: tx-sender, currency: from-currency }
            { balance: (- user-balance amount) }
        )
        
        ;; Create trade record
        (map-set trades
            { trade-id: trade-id }
            {
                trader: tx-sender,
                from-currency: from-currency,
                to-currency: to-currency,
                amount: amount,
                rate: (get rate rate-data),
                status: "pending",
                timestamp: stacks-block-height,
                settlement-date: (+ stacks-block-height u144)
            }
        )
        
        (var-set trade-counter trade-id)
        (ok trade-id)
    )
)

(define-public (settle-trade (trade-id uint))
    (let
        (
            (trade-data (unwrap! (map-get? trades { trade-id: trade-id }) err-trade-not-found))
            (trader (get trader trade-data))
            (to-currency (get to-currency trade-data))
            (amount (get amount trade-data))
            (rate (get rate trade-data))
            (converted-amount (/ (* amount rate) u10000))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-eq (get status trade-data) "pending") err-trade-already-settled)
        
        ;; Update trade status
        (map-set trades
            { trade-id: trade-id }
            (merge trade-data { status: "settled" })
        )
        
        ;; Credit converted amount to trader
        (let
            (
                (current-balance (default-to u0 (get balance (map-get? user-balances { user: trader, currency: to-currency }))))
            )
            (map-set user-balances
                { user: trader, currency: to-currency }
                { balance: (+ current-balance converted-amount) }
            )
        )
        
        (ok converted-amount)
    )
)

(define-public (deposit-currency (currency (string-ascii 3)) (amount uint))
    (let
        (
            (current-balance (default-to u0 (get balance (map-get? user-balances { user: tx-sender, currency: currency }))))
        )
        (map-set user-balances
            { user: tx-sender, currency: currency }
            { balance: (+ current-balance amount) }
        )
        (ok (+ current-balance amount))
    )
)

;; Read-only Functions
(define-read-only (get-exchange-rate (currency-pair (string-ascii 6)))
    (map-get? exchange-rates { currency-pair: currency-pair })
)

(define-read-only (get-trade (trade-id uint))
    (map-get? trades { trade-id: trade-id })
)

(define-read-only (get-user-balance (user principal) (currency (string-ascii 3)))
    (default-to u0 (get balance (map-get? user-balances { user: user, currency: currency })))
)

(define-read-only (get-trade-counter)
    (var-get trade-counter)
)
