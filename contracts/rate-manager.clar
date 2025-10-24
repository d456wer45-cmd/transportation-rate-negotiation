;; Transportation Rate Negotiation Manager
;; Contract for managing carrier selection and rate agreements

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-status (err u103))
(define-constant err-already-exists (err u104))

(define-map carriers
    { carrier-id: principal }
    {
        name: (string-ascii 100),
        service-type: (string-ascii 50),
        rating: uint,
        active: bool,
        registered-at: uint
    }
)

(define-map rate-contracts
    { contract-id: uint }
    {
        shipper: principal,
        carrier: principal,
        route: (string-ascii 100),
        rate-per-mile: uint,
        status: (string-ascii 20),
        start-date: uint,
        end-date: uint,
        terms: (string-ascii 200)
    }
)

(define-map market-rates
    { route: (string-ascii 100) }
    {
        average-rate: uint,
        low-rate: uint,
        high-rate: uint,
        last-updated: uint
    }
)

(define-map negotiation-offers
    { offer-id: uint }
    {
        contract-id: uint,
        proposer: principal,
        proposed-rate: uint,
        status: (string-ascii 20),
        created-at: uint
    }
)

(define-data-var next-contract-id uint u1)
(define-data-var next-offer-id uint u1)

(define-read-only (get-carrier (carrier-id principal))
    (map-get? carriers { carrier-id: carrier-id })
)

(define-read-only (get-rate-contract (contract-id uint))
    (map-get? rate-contracts { contract-id: contract-id })
)

(define-read-only (get-market-rate (route (string-ascii 100)))
    (map-get? market-rates { route: route })
)

(define-read-only (get-negotiation-offer (offer-id uint))
    (map-get? negotiation-offers { offer-id: offer-id })
)

(define-public (register-carrier (name (string-ascii 100)) (service-type (string-ascii 50)))
    (begin
        (asserts! (is-none (map-get? carriers { carrier-id: tx-sender })) err-already-exists)
        (ok (map-set carriers
            { carrier-id: tx-sender }
            {
                name: name,
                service-type: service-type,
                rating: u500,
                active: true,
                registered-at: burn-block-height
            }
        ))
    )
)

(define-public (create-rate-contract (carrier principal) (route (string-ascii 100)) (rate-per-mile uint) (end-date uint) (terms (string-ascii 200)))
    (let
        (
            (contract-id (var-get next-contract-id))
        )
        (asserts! (is-some (map-get? carriers { carrier-id: carrier })) err-not-found)
        (map-set rate-contracts
            { contract-id: contract-id }
            {
                shipper: tx-sender,
                carrier: carrier,
                route: route,
                rate-per-mile: rate-per-mile,
                status: "pending",
                start-date: burn-block-height,
                end-date: end-date,
                terms: terms
            }
        )
        (var-set next-contract-id (+ contract-id u1))
        (ok contract-id)
    )
)

(define-public (submit-counter-offer (contract-id uint) (proposed-rate uint))
    (let
        (
            (offer-id (var-get next-offer-id))
            (rate-contract (unwrap! (map-get? rate-contracts { contract-id: contract-id }) err-not-found))
        )
        (asserts! (is-eq (get status rate-contract) "pending") err-invalid-status)
        (asserts! (or (is-eq (get shipper rate-contract) tx-sender)
                      (is-eq (get carrier rate-contract) tx-sender)) err-unauthorized)
        (map-set negotiation-offers
            { offer-id: offer-id }
            {
                contract-id: contract-id,
                proposer: tx-sender,
                proposed-rate: proposed-rate,
                status: "open",
                created-at: burn-block-height
            }
        )
        (var-set next-offer-id (+ offer-id u1))
        (ok offer-id)
    )
)

(define-public (accept-offer (offer-id uint))
    (let
        (
            (offer (unwrap! (map-get? negotiation-offers { offer-id: offer-id }) err-not-found))
            (rate-contract (unwrap! (map-get? rate-contracts { contract-id: (get contract-id offer) }) err-not-found))
        )
        (asserts! (or (is-eq (get shipper rate-contract) tx-sender)
                      (is-eq (get carrier rate-contract) tx-sender)) err-unauthorized)
        (asserts! (not (is-eq (get proposer offer) tx-sender)) err-unauthorized)
        (map-set rate-contracts
            { contract-id: (get contract-id offer) }
            (merge rate-contract { 
                rate-per-mile: (get proposed-rate offer),
                status: "active"
            })
        )
        (map-set negotiation-offers
            { offer-id: offer-id }
            (merge offer { status: "accepted" })
        )
        (ok true)
    )
)

(define-public (update-market-rate (route (string-ascii 100)) (average-rate uint) (low-rate uint) (high-rate uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (ok (map-set market-rates
            { route: route }
            {
                average-rate: average-rate,
                low-rate: low-rate,
                high-rate: high-rate,
                last-updated: burn-block-height
            }
        ))
    )
)

(define-public (update-carrier-rating (carrier-id principal) (new-rating uint))
    (let
        (
            (carrier (unwrap! (map-get? carriers { carrier-id: carrier-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (ok (map-set carriers
            { carrier-id: carrier-id }
            (merge carrier { rating: new-rating })
        ))
    )
)

(define-public (terminate-contract (contract-id uint))
    (let
        (
            (rate-contract (unwrap! (map-get? rate-contracts { contract-id: contract-id }) err-not-found))
        )
        (asserts! (or (is-eq (get shipper rate-contract) tx-sender)
                      (is-eq (get carrier rate-contract) tx-sender)) err-unauthorized)
        (ok (map-set rate-contracts
            { contract-id: contract-id }
            (merge rate-contract { status: "terminated" })
        ))
    )
)


;; title: rate-manager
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

