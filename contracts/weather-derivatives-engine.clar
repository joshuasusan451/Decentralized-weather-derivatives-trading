;; weather-derivatives-engine.clar
;; Weather derivatives trading platform with oracle-based settlement

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-invalid-status (err u105))
(define-constant err-insufficient-balance (err u106))
(define-constant err-expired (err u107))
(define-constant err-invalid-parameters (err u108))
(define-constant err-not-expired (err u109))
(define-constant err-already-settled (err u110))
(define-constant err-invalid-oracle (err u111))
(define-constant err-position-exists (err u112))

;; Data Variables
(define-data-var contract-nonce uint u0)
(define-data-var position-nonce uint u0)
(define-data-var oracle-nonce uint u0)
(define-data-var platform-fee-rate uint u50) ;; 0.5% (basis points)
(define-data-var min-contract-duration uint u144) ;; ~1 day in blocks
(define-data-var max-contract-duration uint u52560) ;; ~1 year in blocks

;; Data Maps
(define-map WeatherContracts
    { contract-id: uint }
    {
        creator: principal,
        derivative-type: (string-ascii 50),
        location: (string-ascii 100),
        weather-metric: (string-ascii 50),
        strike-value: uint,
        payout-per-unit: uint,
        max-payout: uint,
        collateral: uint,
        start-block: uint,
        expiry-block: uint,
        settlement-block: uint,
        status: (string-ascii 20),
        oracle-id: uint,
        final-reading: uint,
        metadata: (string-ascii 256)
    }
)

(define-map Positions
    { position-id: uint }
    {
        contract-id: uint,
        holder: principal,
        position-type: (string-ascii 10),
        quantity: uint,
        entry-price: uint,
        collateral-locked: uint,
        settled: bool,
        payout: uint,
        metadata: (string-ascii 256)
    }
)

(define-map OracleReadings
    { oracle-id: uint }
    {
        contract-id: uint,
        reading-type: (string-ascii 50),
        location: (string-ascii 100),
        value: uint,
        timestamp: uint,
        verified: bool,
        verifier: principal,
        metadata: (string-ascii 256)
    }
)

(define-map UserContracts
    { user: principal }
    { contract-ids: (list 100 uint) }
)

(define-map UserPositions
    { user: principal }
    { position-ids: (list 100 uint) }
)

(define-map ContractPositions
    { contract-id: uint }
    { position-ids: (list 50 uint) }
)

(define-map OracleProviders
    { provider: principal }
    {
        authorized: bool,
        metric-types: (list 10 (string-ascii 50)),
        reputation-score: uint,
        total-readings: uint
    }
)

(define-map ContractStats
    { contract-id: uint }
    {
        total-long-positions: uint,
        total-short-positions: uint,
        total-collateral: uint,
        total-payouts: uint,
        settlement-reading: uint
    }
)

;; Private Functions
(define-private (is-contract-active (contract-id uint))
    (match (map-get? WeatherContracts { contract-id: contract-id })
        contract-data (and
                        (is-eq (get status contract-data) "active")
                        (>= block-height (get start-block contract-data))
                        (< block-height (get expiry-block contract-data)))
        false
    )
)

(define-private (is-contract-expired (contract-id uint))
    (match (map-get? WeatherContracts { contract-id: contract-id })
        contract-data (>= block-height (get expiry-block contract-data))
        false
    )
)

(define-private (is-authorized-oracle (provider principal))
    (match (map-get? OracleProviders { provider: provider })
        oracle-data (get authorized oracle-data)
        false
    )
)

(define-private (calculate-payout (strike-value uint) (final-reading uint) (payout-per-unit uint) (max-payout uint) (position-type (string-ascii 10)))
    (let
        (
            (difference (if (is-eq position-type "long")
                           (if (> final-reading strike-value)
                               (- final-reading strike-value)
                               u0)
                           (if (> strike-value final-reading)
                               (- strike-value final-reading)
                               u0)))
            (calculated-payout (* difference payout-per-unit))
            (capped-payout (if (> calculated-payout max-payout)
                              max-payout
                              calculated-payout))
        )
        capped-payout
    )
)

(define-private (calculate-platform-fee (amount uint))
    (/ (* amount (var-get platform-fee-rate)) u10000)
)

(define-private (add-contract-to-user (user principal) (contract-id uint))
    (let
        (
            (current-contracts (default-to { contract-ids: (list ) }
                (map-get? UserContracts { user: user })))
            (updated-list (unwrap-panic (as-max-len? 
                (append (get contract-ids current-contracts) contract-id) u100)))
        )
        (map-set UserContracts { user: user } { contract-ids: updated-list })
    )
)

(define-private (add-position-to-user (user principal) (position-id uint))
    (let
        (
            (current-positions (default-to { position-ids: (list ) }
                (map-get? UserPositions { user: user })))
            (updated-list (unwrap-panic (as-max-len? 
                (append (get position-ids current-positions) position-id) u100)))
        )
        (map-set UserPositions { user: user } { position-ids: updated-list })
    )
)

(define-private (add-position-to-contract (contract-id uint) (position-id uint))
    (let
        (
            (current-positions (default-to { position-ids: (list ) }
                (map-get? ContractPositions { contract-id: contract-id })))
            (updated-list (unwrap-panic (as-max-len? 
                (append (get position-ids current-positions) position-id) u50)))
        )
        (map-set ContractPositions { contract-id: contract-id } { position-ids: updated-list })
    )
)

(define-private (update-contract-stats (contract-id uint) (position-type (string-ascii 10)) (quantity uint) (collateral uint))
    (let
        (
            (current-stats (default-to
                { total-long-positions: u0, total-short-positions: u0, total-collateral: u0, total-payouts: u0, settlement-reading: u0 }
                (map-get? ContractStats { contract-id: contract-id })))
            (new-long (if (is-eq position-type "long")
                         (+ (get total-long-positions current-stats) quantity)
                         (get total-long-positions current-stats)))
            (new-short (if (is-eq position-type "short")
                          (+ (get total-short-positions current-stats) quantity)
                          (get total-short-positions current-stats)))
            (new-collateral (+ (get total-collateral current-stats) collateral))
        )
        (map-set ContractStats
            { contract-id: contract-id }
            {
                total-long-positions: new-long,
                total-short-positions: new-short,
                total-collateral: new-collateral,
                total-payouts: (get total-payouts current-stats),
                settlement-reading: (get settlement-reading current-stats)
            }
        )
    )
)

;; Public Functions

;; Create Weather Derivative Contract
(define-public (create-weather-contract
    (derivative-type (string-ascii 50))
    (location (string-ascii 100))
    (weather-metric (string-ascii 50))
    (strike-value uint)
    (payout-per-unit uint)
    (max-payout uint)
    (collateral uint)
    (duration-blocks uint)
    (metadata (string-ascii 256)))
    (let
        (
            (contract-id (+ (var-get contract-nonce) u1))
            (expiry-block (+ block-height duration-blocks))
        )
        (asserts! (> collateral u0) err-invalid-amount)
        (asserts! (> max-payout u0) err-invalid-amount)
        (asserts! (> strike-value u0) err-invalid-parameters)
        (asserts! (> payout-per-unit u0) err-invalid-parameters)
        (asserts! (>= duration-blocks (var-get min-contract-duration)) err-invalid-parameters)
        (asserts! (<= duration-blocks (var-get max-contract-duration)) err-invalid-parameters)
        (asserts! (>= collateral max-payout) err-insufficient-balance)
        
        (try! (stx-transfer? collateral tx-sender (as-contract tx-sender)))
        
        (map-set WeatherContracts
            { contract-id: contract-id }
            {
                creator: tx-sender,
                derivative-type: derivative-type,
                location: location,
                weather-metric: weather-metric,
                strike-value: strike-value,
                payout-per-unit: payout-per-unit,
                max-payout: max-payout,
                collateral: collateral,
                start-block: block-height,
                expiry-block: expiry-block,
                settlement-block: u0,
                status: "active",
                oracle-id: u0,
                final-reading: u0,
                metadata: metadata
            }
        )
        
        (add-contract-to-user tx-sender contract-id)
        (map-set ContractStats { contract-id: contract-id }
            { total-long-positions: u0, total-short-positions: u0, total-collateral: collateral, total-payouts: u0, settlement-reading: u0 })
        (var-set contract-nonce contract-id)
        (ok contract-id)
    )
)

;; Open Position
(define-public (open-position
    (contract-id uint)
    (position-type (string-ascii 10))
    (quantity uint)
    (entry-price uint)
    (collateral-amount uint)
    (metadata (string-ascii 256)))
    (let
        (
            (position-id (+ (var-get position-nonce) u1))
            (contract-data (unwrap! (map-get? WeatherContracts { contract-id: contract-id }) err-not-found))
        )
        (asserts! (is-contract-active contract-id) err-invalid-status)
        (asserts! (> quantity u0) err-invalid-amount)
        (asserts! (> collateral-amount u0) err-invalid-amount)
        (asserts! (or (is-eq position-type "long") (is-eq position-type "short")) err-invalid-parameters)
        
        (try! (stx-transfer? collateral-amount tx-sender (as-contract tx-sender)))
        
        (map-set Positions
            { position-id: position-id }
            {
                contract-id: contract-id,
                holder: tx-sender,
                position-type: position-type,
                quantity: quantity,
                entry-price: entry-price,
                collateral-locked: collateral-amount,
                settled: false,
                payout: u0,
                metadata: metadata
            }
        )
        
        (add-position-to-user tx-sender position-id)
        (add-position-to-contract contract-id position-id)
        (update-contract-stats contract-id position-type quantity collateral-amount)
        (var-set position-nonce position-id)
        (ok position-id)
    )
)

;; Submit Oracle Reading
(define-public (submit-oracle-reading
    (contract-id uint)
    (reading-type (string-ascii 50))
    (location (string-ascii 100))
    (value uint)
    (timestamp uint)
    (metadata (string-ascii 256)))
    (let
        (
            (oracle-id (+ (var-get oracle-nonce) u1))
            (contract-data (unwrap! (map-get? WeatherContracts { contract-id: contract-id }) err-not-found))
        )
        (asserts! (is-authorized-oracle tx-sender) err-invalid-oracle)
        (asserts! (is-contract-expired contract-id) err-not-expired)
        (asserts! (is-eq (get status contract-data) "active") err-already-settled)
        
        (map-set OracleReadings
            { oracle-id: oracle-id }
            {
                contract-id: contract-id,
                reading-type: reading-type,
                location: location,
                value: value,
                timestamp: timestamp,
                verified: true,
                verifier: tx-sender,
                metadata: metadata
            }
        )
        
        (var-set oracle-nonce oracle-id)
        (ok oracle-id)
    )
)

;; Settle Contract
(define-public (settle-contract (contract-id uint) (oracle-id uint))
    (let
        (
            (contract-data (unwrap! (map-get? WeatherContracts { contract-id: contract-id }) err-not-found))
            (oracle-reading (unwrap! (map-get? OracleReadings { oracle-id: oracle-id }) err-not-found))
            (final-value (get value oracle-reading))
        )
        (asserts! (is-contract-expired contract-id) err-not-expired)
        (asserts! (is-eq (get status contract-data) "active") err-already-settled)
        (asserts! (is-eq (get contract-id oracle-reading) contract-id) err-invalid-oracle)
        (asserts! (get verified oracle-reading) err-invalid-oracle)
        
        (map-set WeatherContracts
            { contract-id: contract-id }
            (merge contract-data {
                status: "settled",
                settlement-block: block-height,
                oracle-id: oracle-id,
                final-reading: final-value
            })
        )
        
        (let
            (
                (current-stats (unwrap! (map-get? ContractStats { contract-id: contract-id }) err-not-found))
            )
            (map-set ContractStats
                { contract-id: contract-id }
                (merge current-stats { settlement-reading: final-value })
            )
        )
        
        (ok true)
    )
)

;; Claim Position Payout
(define-public (claim-position-payout (position-id uint))
    (let
        (
            (position (unwrap! (map-get? Positions { position-id: position-id }) err-not-found))
            (contract-data (unwrap! (map-get? WeatherContracts { contract-id: (get contract-id position) }) err-not-found))
            (strike-value (get strike-value contract-data))
            (final-reading (get final-reading contract-data))
            (payout-per-unit (get payout-per-unit contract-data))
            (max-payout (get max-payout contract-data))
            (position-type (get position-type position))
            (quantity (get quantity position))
            (calculated-payout (* (calculate-payout strike-value final-reading payout-per-unit max-payout position-type) quantity))
            (platform-fee (calculate-platform-fee calculated-payout))
            (net-payout (- calculated-payout platform-fee))
            (total-return (+ net-payout (get collateral-locked position)))
        )
        (asserts! (is-eq (get holder position) tx-sender) err-unauthorized)
        (asserts! (is-eq (get status contract-data) "settled") err-invalid-status)
        (asserts! (not (get settled position)) err-already-settled)
        
        (if (> total-return u0)
            (try! (as-contract (stx-transfer? total-return tx-sender (get holder position))))
            true
        )
        
        (map-set Positions
            { position-id: position-id }
            (merge position {
                settled: true,
                payout: net-payout
            })
        )
        
        (let
            (
                (current-stats (unwrap! (map-get? ContractStats { contract-id: (get contract-id position) }) err-not-found))
            )
            (map-set ContractStats
                { contract-id: (get contract-id position) }
                (merge current-stats {
                    total-payouts: (+ (get total-payouts current-stats) net-payout)
                })
            )
        )
        
        (ok net-payout)
    )
)

;; Close Position Early (before settlement)
(define-public (close-position (position-id uint))
    (let
        (
            (position (unwrap! (map-get? Positions { position-id: position-id }) err-not-found))
            (contract-data (unwrap! (map-get? WeatherContracts { contract-id: (get contract-id position) }) err-not-found))
            (collateral-locked (get collateral-locked position))
        )
        (asserts! (is-eq (get holder position) tx-sender) err-unauthorized)
        (asserts! (is-contract-active (get contract-id position)) err-invalid-status)
        (asserts! (not (get settled position)) err-already-settled)
        
        (try! (as-contract (stx-transfer? collateral-locked tx-sender (get holder position))))
        
        (map-set Positions
            { position-id: position-id }
            (merge position {
                settled: true,
                payout: u0
            })
        )
        
        (ok collateral-locked)
    )
)

;; Authorize Oracle Provider
(define-public (authorize-oracle
    (provider principal)
    (metric-types (list 10 (string-ascii 50))))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set OracleProviders
            { provider: provider }
            {
                authorized: true,
                metric-types: metric-types,
                reputation-score: u100,
                total-readings: u0
            }
        )
        (ok true)
    )
)

;; Revoke Oracle Authorization
(define-public (revoke-oracle (provider principal))
    (let
        (
            (oracle-data (unwrap! (map-get? OracleProviders { provider: provider }) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set OracleProviders
            { provider: provider }
            (merge oracle-data { authorized: false })
        )
        (ok true)
    )
)

;; Update Platform Fee Rate
(define-public (set-platform-fee-rate (new-rate uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-rate u500) err-invalid-amount)
        (var-set platform-fee-rate new-rate)
        (ok true)
    )
)

;; Update Contract Duration Limits
(define-public (set-contract-duration-limits (min-duration uint) (max-duration uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (< min-duration max-duration) err-invalid-parameters)
        (var-set min-contract-duration min-duration)
        (var-set max-contract-duration max-duration)
        (ok true)
    )
)

;; Read-only Functions

(define-read-only (get-contract (contract-id uint))
    (map-get? WeatherContracts { contract-id: contract-id })
)

(define-read-only (get-position (position-id uint))
    (map-get? Positions { position-id: position-id })
)

(define-read-only (get-oracle-reading (oracle-id uint))
    (map-get? OracleReadings { oracle-id: oracle-id })
)

(define-read-only (get-user-contracts (user principal))
    (map-get? UserContracts { user: user })
)

(define-read-only (get-user-positions (user principal))
    (map-get? UserPositions { user: user })
)

(define-read-only (get-contract-positions (contract-id uint))
    (map-get? ContractPositions { contract-id: contract-id })
)

(define-read-only (get-oracle-provider (provider principal))
    (map-get? OracleProviders { provider: provider })
)

(define-read-only (get-contract-stats (contract-id uint))
    (map-get? ContractStats { contract-id: contract-id })
)

(define-read-only (get-contract-count)
    (var-get contract-nonce)
)

(define-read-only (get-position-count)
    (var-get position-nonce)
)

(define-read-only (get-oracle-count)
    (var-get oracle-nonce)
)

(define-read-only (get-platform-fee-rate)
    (var-get platform-fee-rate)
)

(define-read-only (get-contract-duration-limits)
    {
        min-duration: (var-get min-contract-duration),
        max-duration: (var-get max-contract-duration)
    }
)


;; title: weather-derivatives-engine
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

