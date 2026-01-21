;; title: DrawdownProtocol
;; version: 1.0.0
;; summary: Atmospheric restoration protocol for carbon extraction technology
;; description: Tokenizes carbon extraction technology deployment, climate reversal
;;              infrastructure, and greenhouse gas removal system advancement indicators

;; ============================================
;; TRAITS
;; ============================================

;; ============================================
;; FUNGIBLE TOKEN DEFINITIONS
;; ============================================

;; DRAW token - Main protocol token representing carbon credits
(define-fungible-token draw-token)

;; ============================================
;; CONSTANTS
;; ============================================

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-AMOUNT (err u103))
(define-constant ERR-INSUFFICIENT-BALANCE (err u104))
(define-constant ERR-PROJECT-NOT-ACTIVE (err u105))
(define-constant ERR-INVALID-STATUS (err u106))
(define-constant ERR-VERIFICATION-PENDING (err u107))
(define-constant ERR-INVALID-PARAMETERS (err u108))
(define-constant ERR-COOLDOWN-ACTIVE (err u109))

;; Project status constants
(define-constant STATUS-PROPOSED u1)
(define-constant STATUS-VERIFIED u2)
(define-constant STATUS-ACTIVE u3)
(define-constant STATUS-COMPLETED u4)
(define-constant STATUS-SUSPENDED u5)

;; Technology type constants
(define-constant TECH-DIRECT-AIR-CAPTURE u1)
(define-constant TECH-OCEAN-ALKALINITY u2)
(define-constant TECH-BIOENERGY-CCS u3)
(define-constant TECH-ENHANCED-WEATHERING u4)
(define-constant TECH-AFFORESTATION u5)

;; Protocol parameters
(define-constant VERIFICATION-THRESHOLD u3)
(define-constant MIN-STAKE-AMOUNT u1000000) ;; 1 DRAW token (6 decimals)
(define-constant TOKENS-PER-TON-CO2 u1000000) ;; 1 DRAW per ton CO2 removed

;; ============================================
;; DATA VARIABLES
;; ============================================

;; Contract administrator
(define-data-var contract-admin principal tx-sender)

;; Protocol statistics
(define-data-var total-carbon-removed uint u0)
(define-data-var total-projects uint u0)
(define-data-var total-verifiers uint u0)
(define-data-var protocol-paused bool false)

;; ============================================
;; DATA MAPS
;; ============================================

;; Carbon removal projects
(define-map carbon-projects
    { project-id: uint }
    {
        owner: principal,
        name: (string-ascii 64),
        technology-type: uint,
        location: (string-ascii 128),
        carbon-capacity: uint,
        carbon-removed: uint,
        status: uint,
        created-at: uint,
        verified-at: uint,
        verifications: uint
    }
)

;; Project verifiers registry
(define-map verifiers
    { verifier: principal }
    {
        is-active: bool,
        projects-verified: uint,
        stake-amount: uint,
        reputation-score: uint,
        registered-at: uint
    }
)

;; Verification records
(define-map project-verifications
    { project-id: uint, verifier: principal }
    {
        verified: bool,
        carbon-verified: uint,
        verification-date: uint,
        notes-hash: (buff 32)
    }
)

;; Carbon credit ownership tracking
(define-map carbon-credits
    { owner: principal, project-id: uint }
    {
        credits: uint,
        retired: uint,
        last-updated: uint
    }
)

;; Greenhouse gas removal indicators
(define-map ghg-indicators
    { project-id: uint, indicator-id: uint }
    {
        indicator-name: (string-ascii 64),
        baseline-value: uint,
        current-value: uint,
        target-value: uint,
        measurement-unit: (string-ascii 32),
        last-measured: uint
    }
)

;; Infrastructure deployment tracking
(define-map infrastructure-deployments
    { project-id: uint, deployment-id: uint }
    {
        deployment-type: (string-ascii 64),
        capacity: uint,
        operational-since: uint,
        efficiency-rating: uint,
        status: uint
    }
)

;; User participation tracking
(define-map user-participation
    { user: principal }
    {
        projects-supported: uint,
        total-credits-owned: uint,
        total-credits-retired: uint,
        joined-at: uint
    }
)

;; Project counter for unique IDs
(define-data-var next-project-id uint u1)
(define-data-var next-indicator-id uint u1)
(define-data-var next-deployment-id uint u1)

;; ============================================
;; AUTHORIZATION FUNCTIONS
;; ============================================

(define-private (is-admin)
    (is-eq tx-sender (var-get contract-admin))
)

(define-private (is-active-verifier (verifier principal))
    (match (map-get? verifiers { verifier: verifier })
        verifier-data (get is-active verifier-data)
        false
    )
)

;; ============================================
;; PUBLIC FUNCTIONS
;; ============================================

;; Register a new carbon removal project
(define-public (register-project
    (name (string-ascii 64))
    (technology-type uint)
    (location (string-ascii 128))
    (carbon-capacity uint))
    (let
        (
            (project-id (var-get next-project-id))
            (caller tx-sender)
        )
        ;; Validate inputs
        (asserts! (not (var-get protocol-paused)) ERR-NOT-AUTHORIZED)
        (asserts! (> carbon-capacity u0) ERR-INVALID-PARAMETERS)
        (asserts! (and (>= technology-type u1) (<= technology-type u5)) ERR-INVALID-PARAMETERS)

        ;; Create project
        (map-set carbon-projects
            { project-id: project-id }
            {
                owner: caller,
                name: name,
                technology-type: technology-type,
                location: location,
                carbon-capacity: carbon-capacity,
                carbon-removed: u0,
                status: STATUS-PROPOSED,
                created-at: stacks-block-height,
                verified-at: u0,
                verifications: u0
            }
        )

        ;; Initialize user participation if new
        (match (map-get? user-participation { user: caller })
            existing true
            (map-set user-participation
                { user: caller }
                {
                    projects-supported: u0,
                    total-credits-owned: u0,
                    total-credits-retired: u0,
                    joined-at: stacks-block-height
                }
            )
        )

        ;; Update counters
        (var-set next-project-id (+ project-id u1))
        (var-set total-projects (+ (var-get total-projects) u1))

        (ok project-id)
    )
)

;; Register as a verifier
(define-public (register-verifier (stake-amount uint))
    (let
        (
            (caller tx-sender)
        )
        ;; Check not already registered
        (asserts! (is-none (map-get? verifiers { verifier: caller })) ERR-ALREADY-EXISTS)
        (asserts! (>= stake-amount MIN-STAKE-AMOUNT) ERR-INVALID-AMOUNT)

        ;; Transfer stake
        (try! (ft-transfer? draw-token stake-amount caller (as-contract tx-sender)))

        ;; Register verifier
        (map-set verifiers
            { verifier: caller }
            {
                is-active: true,
                projects-verified: u0,
                stake-amount: stake-amount,
                reputation-score: u100,
                registered-at: stacks-block-height
            }
        )

        (var-set total-verifiers (+ (var-get total-verifiers) u1))
        (ok true)
    )
)

;; Verify a carbon removal project
(define-public (verify-project
    (project-id uint)
    (carbon-verified uint)
    (notes-hash (buff 32)))
    (let
        (
            (caller tx-sender)
            (project (unwrap! (map-get? carbon-projects { project-id: project-id }) ERR-NOT-FOUND))
            (verifier-data (unwrap! (map-get? verifiers { verifier: caller }) ERR-NOT-AUTHORIZED))
        )
        ;; Validate verifier
        (asserts! (get is-active verifier-data) ERR-NOT-AUTHORIZED)

        ;; Check not already verified by this verifier
        (asserts! (is-none (map-get? project-verifications { project-id: project-id, verifier: caller })) ERR-ALREADY-EXISTS)

        ;; Validate carbon amount
        (asserts! (<= carbon-verified (get carbon-capacity project)) ERR-INVALID-AMOUNT)

        ;; Record verification
        (map-set project-verifications
            { project-id: project-id, verifier: caller }
            {
                verified: true,
                carbon-verified: carbon-verified,
                verification-date: stacks-block-height,
                notes-hash: notes-hash
            }
        )

        ;; Update verifier stats
        (map-set verifiers
            { verifier: caller }
            (merge verifier-data { projects-verified: (+ (get projects-verified verifier-data) u1) })
        )

        ;; Update project verification count
        (let
            (
                (new-verifications (+ (get verifications project) u1))
                (new-status (if (>= new-verifications VERIFICATION-THRESHOLD) STATUS-VERIFIED (get status project)))
            )
            (map-set carbon-projects
                { project-id: project-id }
                (merge project {
                    verifications: new-verifications,
                    status: new-status,
                    verified-at: (if (is-eq new-status STATUS-VERIFIED) stacks-block-height (get verified-at project))
                })
            )
        )

        (ok true)
    )
)

;; Activate a verified project
(define-public (activate-project (project-id uint))
    (let
        (
            (project (unwrap! (map-get? carbon-projects { project-id: project-id }) ERR-NOT-FOUND))
        )
        ;; Only admin or project owner can activate
        (asserts! (or (is-admin) (is-eq tx-sender (get owner project))) ERR-NOT-AUTHORIZED)

        ;; Must be verified
        (asserts! (is-eq (get status project) STATUS-VERIFIED) ERR-INVALID-STATUS)

        ;; Activate
        (map-set carbon-projects
            { project-id: project-id }
            (merge project { status: STATUS-ACTIVE })
        )

        (ok true)
    )
)

;; Report carbon removal and mint tokens
(define-public (report-carbon-removal (project-id uint) (tons-removed uint))
    (let
        (
            (project (unwrap! (map-get? carbon-projects { project-id: project-id }) ERR-NOT-FOUND))
            (tokens-to-mint (* tons-removed TOKENS-PER-TON-CO2))
        )
        ;; Only project owner can report
        (asserts! (is-eq tx-sender (get owner project)) ERR-NOT-AUTHORIZED)

        ;; Project must be active
        (asserts! (is-eq (get status project) STATUS-ACTIVE) ERR-PROJECT-NOT-ACTIVE)

        ;; Cannot exceed capacity
        (asserts! (<= (+ (get carbon-removed project) tons-removed) (get carbon-capacity project)) ERR-INVALID-AMOUNT)

        ;; Mint DRAW tokens to project owner
        (try! (ft-mint? draw-token tokens-to-mint (get owner project)))

        ;; Update project stats
        (map-set carbon-projects
            { project-id: project-id }
            (merge project { carbon-removed: (+ (get carbon-removed project) tons-removed) })
        )

        ;; Update global stats
        (var-set total-carbon-removed (+ (var-get total-carbon-removed) tons-removed))

        ;; Update user credits
        (let
            (
                (current-credits (default-to
                    { credits: u0, retired: u0, last-updated: u0 }
                    (map-get? carbon-credits { owner: (get owner project), project-id: project-id })
                ))
            )
            (map-set carbon-credits
                { owner: (get owner project), project-id: project-id }
                {
                    credits: (+ (get credits current-credits) tokens-to-mint),
                    retired: (get retired current-credits),
                    last-updated: stacks-block-height
                }
            )
        )

        (ok tokens-to-mint)
    )
)

;; Retire carbon credits (permanent removal from circulation)
(define-public (retire-credits (amount uint))
    (let
        (
            (caller tx-sender)
            (user-data (default-to
                { projects-supported: u0, total-credits-owned: u0, total-credits-retired: u0, joined-at: stacks-block-height }
                (map-get? user-participation { user: caller })
            ))
        )
        ;; Validate amount
        (asserts! (> amount u0) ERR-INVALID-AMOUNT)

        ;; Burn tokens
        (try! (ft-burn? draw-token amount caller))

        ;; Update user stats
        (map-set user-participation
            { user: caller }
            (merge user-data { total-credits-retired: (+ (get total-credits-retired user-data) amount) })
        )

        (ok true)
    )
)

;; Add GHG removal indicator to a project
(define-public (add-ghg-indicator
    (project-id uint)
    (indicator-name (string-ascii 64))
    (baseline-value uint)
    (target-value uint)
    (measurement-unit (string-ascii 32)))
    (let
        (
            (project (unwrap! (map-get? carbon-projects { project-id: project-id }) ERR-NOT-FOUND))
            (indicator-id (var-get next-indicator-id))
        )
        ;; Only project owner can add indicators
        (asserts! (is-eq tx-sender (get owner project)) ERR-NOT-AUTHORIZED)

        ;; Create indicator
        (map-set ghg-indicators
            { project-id: project-id, indicator-id: indicator-id }
            {
                indicator-name: indicator-name,
                baseline-value: baseline-value,
                current-value: baseline-value,
                target-value: target-value,
                measurement-unit: measurement-unit,
                last-measured: stacks-block-height
            }
        )

        (var-set next-indicator-id (+ indicator-id u1))
        (ok indicator-id)
    )
)

;; Update GHG indicator measurement
(define-public (update-indicator (project-id uint) (indicator-id uint) (new-value uint))
    (let
        (
            (project (unwrap! (map-get? carbon-projects { project-id: project-id }) ERR-NOT-FOUND))
            (indicator (unwrap! (map-get? ghg-indicators { project-id: project-id, indicator-id: indicator-id }) ERR-NOT-FOUND))
        )
        ;; Only project owner or admin can update
        (asserts! (or (is-admin) (is-eq tx-sender (get owner project))) ERR-NOT-AUTHORIZED)

        ;; Update indicator
        (map-set ghg-indicators
            { project-id: project-id, indicator-id: indicator-id }
            (merge indicator {
                current-value: new-value,
                last-measured: stacks-block-height
            })
        )

        (ok true)
    )
)

;; Register infrastructure deployment
(define-public (register-infrastructure
    (project-id uint)
    (deployment-type (string-ascii 64))
    (capacity uint)
    (efficiency-rating uint))
    (let
        (
            (project (unwrap! (map-get? carbon-projects { project-id: project-id }) ERR-NOT-FOUND))
            (deployment-id (var-get next-deployment-id))
        )
        ;; Only project owner can register infrastructure
        (asserts! (is-eq tx-sender (get owner project)) ERR-NOT-AUTHORIZED)

        ;; Efficiency must be 0-100
        (asserts! (<= efficiency-rating u100) ERR-INVALID-PARAMETERS)

        ;; Create deployment record
        (map-set infrastructure-deployments
            { project-id: project-id, deployment-id: deployment-id }
            {
                deployment-type: deployment-type,
                capacity: capacity,
                operational-since: stacks-block-height,
                efficiency-rating: efficiency-rating,
                status: STATUS-ACTIVE
            }
        )

        (var-set next-deployment-id (+ deployment-id u1))
        (ok deployment-id)
    )
)

;; Transfer DRAW tokens
(define-public (transfer (amount uint) (sender principal) (recipient principal) (memo (optional (buff 34))))
    (begin
        (asserts! (is-eq tx-sender sender) ERR-NOT-AUTHORIZED)
        (try! (ft-transfer? draw-token amount sender recipient))
        (match memo to-print (print to-print) 0x)
        (ok true)
    )
)

;; ============================================
;; ADMIN FUNCTIONS
;; ============================================

;; Transfer admin role
(define-public (set-admin (new-admin principal))
    (begin
        (asserts! (is-admin) ERR-NOT-AUTHORIZED)
        (var-set contract-admin new-admin)
        (ok true)
    )
)

;; Pause/unpause protocol
(define-public (set-protocol-paused (paused bool))
    (begin
        (asserts! (is-admin) ERR-NOT-AUTHORIZED)
        (var-set protocol-paused paused)
        (ok true)
    )
)

;; Suspend a project
(define-public (suspend-project (project-id uint))
    (let
        (
            (project (unwrap! (map-get? carbon-projects { project-id: project-id }) ERR-NOT-FOUND))
        )
        (asserts! (is-admin) ERR-NOT-AUTHORIZED)

        (map-set carbon-projects
            { project-id: project-id }
            (merge project { status: STATUS-SUSPENDED })
        )

        (ok true)
    )
)

;; Deactivate a verifier
(define-public (deactivate-verifier (verifier principal))
    (let
        (
            (verifier-data (unwrap! (map-get? verifiers { verifier: verifier }) ERR-NOT-FOUND))
        )
        (asserts! (is-admin) ERR-NOT-AUTHORIZED)

        (map-set verifiers
            { verifier: verifier }
            (merge verifier-data { is-active: false })
        )

        (ok true)
    )
)

;; Admin mint for initial distribution
(define-public (admin-mint (amount uint) (recipient principal))
    (begin
        (asserts! (is-admin) ERR-NOT-AUTHORIZED)
        (ft-mint? draw-token amount recipient)
    )
)

;; ============================================
;; READ-ONLY FUNCTIONS
;; ============================================

;; Get project details
(define-read-only (get-project (project-id uint))
    (map-get? carbon-projects { project-id: project-id })
)

;; Get verifier details
(define-read-only (get-verifier (verifier principal))
    (map-get? verifiers { verifier: verifier })
)

;; Get verification record
(define-read-only (get-project-verification (project-id uint) (verifier principal))
    (map-get? project-verifications { project-id: project-id, verifier: verifier })
)

;; Get carbon credits for user and project
(define-read-only (get-carbon-credits (owner principal) (project-id uint))
    (map-get? carbon-credits { owner: owner, project-id: project-id })
)

;; Get GHG indicator
(define-read-only (get-ghg-indicator (project-id uint) (indicator-id uint))
    (map-get? ghg-indicators { project-id: project-id, indicator-id: indicator-id })
)

;; Get infrastructure deployment
(define-read-only (get-infrastructure (project-id uint) (deployment-id uint))
    (map-get? infrastructure-deployments { project-id: project-id, deployment-id: deployment-id })
)

;; Get user participation data
(define-read-only (get-user-participation (user principal))
    (map-get? user-participation { user: user })
)

;; Get protocol statistics
(define-read-only (get-protocol-stats)
    {
        total-carbon-removed: (var-get total-carbon-removed),
        total-projects: (var-get total-projects),
        total-verifiers: (var-get total-verifiers),
        protocol-paused: (var-get protocol-paused)
    }
)

;; Get token balance
(define-read-only (get-balance (account principal))
    (ok (ft-get-balance draw-token account))
)

;; Get token name
(define-read-only (get-name)
    (ok "Drawdown Protocol Token")
)

;; Get token symbol
(define-read-only (get-symbol)
    (ok "DRAW")
)

;; Get token decimals
(define-read-only (get-decimals)
    (ok u6)
)

;; Get total supply
(define-read-only (get-total-supply)
    (ok (ft-get-supply draw-token))
)

;; Check if principal is admin
(define-read-only (is-contract-admin (account principal))
    (is-eq account (var-get contract-admin))
)

;; Check if protocol is paused
(define-read-only (is-protocol-paused)
    (var-get protocol-paused)
)

;; Calculate indicator progress percentage
(define-read-only (get-indicator-progress (project-id uint) (indicator-id uint))
    (match (map-get? ghg-indicators { project-id: project-id, indicator-id: indicator-id })
        indicator
        (let
            (
                (baseline (get baseline-value indicator))
                (current (get current-value indicator))
                (target (get target-value indicator))
            )
            (if (is-eq target baseline)
                (ok u100)
                (ok (/ (* (- current baseline) u100) (- target baseline)))
            )
        )
        ERR-NOT-FOUND
    )
)

;; Get technology type name
(define-read-only (get-technology-name (tech-type uint))
    (if (is-eq tech-type TECH-DIRECT-AIR-CAPTURE)
        (ok "Direct Air Capture")
        (if (is-eq tech-type TECH-OCEAN-ALKALINITY)
            (ok "Ocean Alkalinity Enhancement")
            (if (is-eq tech-type TECH-BIOENERGY-CCS)
                (ok "Bioenergy with CCS")
                (if (is-eq tech-type TECH-ENHANCED-WEATHERING)
                    (ok "Enhanced Weathering")
                    (if (is-eq tech-type TECH-AFFORESTATION)
                        (ok "Afforestation/Reforestation")
                        ERR-NOT-FOUND
                    )
                )
            )
        )
    )
)
