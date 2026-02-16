;; title: HydrogenStack
;; version: 1.0.0
;; summary: Hydrogen economy and fuel cell infrastructure buildout exposure
;; description: Smart contract for managing hydrogen infrastructure investments,
;;              fuel cell stations, and carbon credit tracking

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-insufficient-funds (err u103))
(define-constant err-invalid-status (err u104))
(define-constant err-unauthorized (err u105))

;; data vars
(define-data-var project-counter uint u0)
(define-data-var station-counter uint u0)
(define-data-var total-carbon-credits uint u0)

;; data maps

;; Infrastructure projects tracking
(define-map infrastructure-projects
    uint
    {
        owner: principal,
        name: (string-ascii 50),
        location: (string-ascii 100),
        capacity-mw: uint,
        investment-amount: uint,
        status: (string-ascii 20),
        carbon-credits-generated: uint,
        created-at: uint
    }
)

;; Fuel cell stations
(define-map fuel-cell-stations
    uint
    {
        operator: principal,
        location: (string-ascii 100),
        capacity-kg-per-day: uint,
        operational: bool,
        total-dispensed: uint,
        created-at: uint
    }
)

;; Investment tracking per user
(define-map user-investments
    principal
    {
        total-invested: uint,
        projects-count: uint,
        carbon-credits-earned: uint
    }
)

;; Project investors
(define-map project-investors
    { project-id: uint, investor: principal }
    { amount: uint, share-percentage: uint }
)

;; Station usage tracking
(define-map station-usage
    { station-id: uint, date: uint }
    { hydrogen-dispensed: uint, transactions: uint }
)

;; read only functions

(define-read-only (get-project (project-id uint))
    (map-get? infrastructure-projects project-id)
)

(define-read-only (get-station (station-id uint))
    (map-get? fuel-cell-stations station-id)
)

(define-read-only (get-user-investments (user principal))
    (default-to
        { total-invested: u0, projects-count: u0, carbon-credits-earned: u0 }
        (map-get? user-investments user)
    )
)

(define-read-only (get-project-investment (project-id uint) (investor principal))
    (map-get? project-investors { project-id: project-id, investor: investor })
)

(define-read-only (get-station-usage (station-id uint) (date uint))
    (map-get? station-usage { station-id: station-id, date: date })
)

(define-read-only (get-total-carbon-credits)
    (var-get total-carbon-credits)
)

(define-read-only (get-project-counter)
    (var-get project-counter)
)

(define-read-only (get-station-counter)
    (var-get station-counter)
)

;; public functions

;; Register a new hydrogen infrastructure project
(define-public (register-infrastructure-project
    (name (string-ascii 50))
    (location (string-ascii 100))
    (capacity-mw uint)
    (investment-amount uint))
    (let
        (
            (project-id (+ (var-get project-counter) u1))
        )
        (asserts! (> investment-amount u0) err-insufficient-funds)

        (map-set infrastructure-projects project-id
            {
                owner: tx-sender,
                name: name,
                location: location,
                capacity-mw: capacity-mw,
                investment-amount: investment-amount,
                status: "planning",
                carbon-credits-generated: u0,
                created-at: stacks-block-height
            }
        )

        (var-set project-counter project-id)

        ;; Update user investments
        (let
            (
                (current-investments (get-user-investments tx-sender))
            )
            (map-set user-investments tx-sender
                {
                    total-invested: (+ (get total-invested current-investments) investment-amount),
                    projects-count: (+ (get projects-count current-investments) u1),
                    carbon-credits-earned: (get carbon-credits-earned current-investments)
                }
            )
        )

        (ok project-id)
    )
)

;; Update project status
(define-public (update-project-status (project-id uint) (new-status (string-ascii 20)))
    (let
        (
            (project (unwrap! (map-get? infrastructure-projects project-id) err-not-found))
        )
        (asserts! (is-eq (get owner project) tx-sender) err-unauthorized)

        (map-set infrastructure-projects project-id
            (merge project { status: new-status })
        )

        (ok true)
    )
)

;; Register a fuel cell station
(define-public (register-fuel-cell-station
    (location (string-ascii 100))
    (capacity-kg-per-day uint))
    (let
        (
            (station-id (+ (var-get station-counter) u1))
        )
        (asserts! (> capacity-kg-per-day u0) err-invalid-status)

        (map-set fuel-cell-stations station-id
            {
                operator: tx-sender,
                location: location,
                capacity-kg-per-day: capacity-kg-per-day,
                operational: true,
                total-dispensed: u0,
                created-at: stacks-block-height
            }
        )

        (var-set station-counter station-id)
        (ok station-id)
    )
)

;; Record hydrogen dispensed at a station
(define-public (record-hydrogen-dispensed (station-id uint) (amount-kg uint) (date uint))
    (let
        (
            (station (unwrap! (map-get? fuel-cell-stations station-id) err-not-found))
            (current-usage (default-to
                { hydrogen-dispensed: u0, transactions: u0 }
                (map-get? station-usage { station-id: station-id, date: date })
            ))
        )
        (asserts! (is-eq (get operator station) tx-sender) err-unauthorized)
        (asserts! (get operational station) err-invalid-status)

        ;; Update station total
        (map-set fuel-cell-stations station-id
            (merge station { total-dispensed: (+ (get total-dispensed station) amount-kg) })
        )

        ;; Update daily usage
        (map-set station-usage { station-id: station-id, date: date }
            {
                hydrogen-dispensed: (+ (get hydrogen-dispensed current-usage) amount-kg),
                transactions: (+ (get transactions current-usage) u1)
            }
        )

        (ok true)
    )
)

;; Invest in a project
(define-public (invest-in-project (project-id uint) (amount uint) (share-percentage uint))
    (let
        (
            (project (unwrap! (map-get? infrastructure-projects project-id) err-not-found))
            (current-investments (get-user-investments tx-sender))
        )
        (asserts! (> amount u0) err-insufficient-funds)
        (asserts! (<= share-percentage u100) err-invalid-status)

        ;; Record project investment
        (map-set project-investors
            { project-id: project-id, investor: tx-sender }
            { amount: amount, share-percentage: share-percentage }
        )

        ;; Update user investments
        (map-set user-investments tx-sender
            {
                total-invested: (+ (get total-invested current-investments) amount),
                projects-count: (get projects-count current-investments),
                carbon-credits-earned: (get carbon-credits-earned current-investments)
            }
        )

        (ok true)
    )
)

;; Award carbon credits to a project
(define-public (award-carbon-credits (project-id uint) (credits uint))
    (let
        (
            (project (unwrap! (map-get? infrastructure-projects project-id) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)

        ;; Update project carbon credits
        (map-set infrastructure-projects project-id
            (merge project
                { carbon-credits-generated: (+ (get carbon-credits-generated project) credits) }
            )
        )

        ;; Update project owner's carbon credits
        (let
            (
                (owner-investments (get-user-investments (get owner project)))
            )
            (map-set user-investments (get owner project)
                (merge owner-investments
                    { carbon-credits-earned: (+ (get carbon-credits-earned owner-investments) credits) }
                )
            )
        )

        ;; Update total carbon credits
        (var-set total-carbon-credits (+ (var-get total-carbon-credits) credits))

        (ok true)
    )
)

;; Toggle station operational status
(define-public (toggle-station-status (station-id uint))
    (let
        (
            (station (unwrap! (map-get? fuel-cell-stations station-id) err-not-found))
        )
        (asserts! (is-eq (get operator station) tx-sender) err-unauthorized)

        (map-set fuel-cell-stations station-id
            (merge station { operational: (not (get operational station)) })
        )

        (ok true)
    )
)
