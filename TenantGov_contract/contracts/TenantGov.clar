;; title: TenantGov
;; version: 1.0.0
;; summary: Tenant voting contract for building management policies and community governance
;; description: A comprehensive governance system enabling tenant voting on policies,
;;              dispute resolution mechanisms, and multi-sig landlord-tenant coordination.

;; ============================================
;; Constants
;; ============================================

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ALREADY-REGISTERED (err u101))
(define-constant ERR-NOT-REGISTERED (err u102))
(define-constant ERR-PROPOSAL-NOT-FOUND (err u103))
(define-constant ERR-PROPOSAL-EXPIRED (err u104))
(define-constant ERR-PROPOSAL-ACTIVE (err u105))
(define-constant ERR-ALREADY-VOTED (err u106))
(define-constant ERR-DISPUTE-NOT-FOUND (err u107))
(define-constant ERR-DISPUTE-RESOLVED (err u108))
(define-constant ERR-INVALID-INPUT (err u109))
(define-constant ERR-MULTISIG-NOT-FOUND (err u110))
(define-constant ERR-ALREADY-SIGNED (err u111))
(define-constant ERR-INSUFFICIENT-SIGNATURES (err u112))
(define-constant ERR-MULTISIG-EXECUTED (err u113))
(define-constant ERR-NOT-TENANT (err u114))
(define-constant ERR-NOT-LANDLORD (err u115))
(define-constant ERR-BUILDING-NOT-FOUND (err u116))

;; Proposal types
(define-constant PROPOSAL-TYPE-POLICY u1)
(define-constant PROPOSAL-TYPE-MAINTENANCE u2)
(define-constant PROPOSAL-TYPE-AMENITY u3)
(define-constant PROPOSAL-TYPE-RULE-CHANGE u4)

;; Dispute status
(define-constant DISPUTE-STATUS-OPEN u1)
(define-constant DISPUTE-STATUS-UNDER-REVIEW u2)
(define-constant DISPUTE-STATUS-RESOLVED u3)
(define-constant DISPUTE-STATUS-ESCALATED u4)

;; Multisig action types
(define-constant ACTION-EMERGENCY-MAINTENANCE u1)
(define-constant ACTION-LEASE-MODIFICATION u2)
(define-constant ACTION-FEE-ADJUSTMENT u3)
(define-constant ACTION-EVICTION-PROCEEDING u4)

;; Voting thresholds (in basis points - 5000 = 50%)
(define-constant QUORUM-THRESHOLD u3000) ;; 30% quorum required
(define-constant APPROVAL-THRESHOLD u5000) ;; 50% approval needed

;; Time constants (in blocks, ~10 min per block)
(define-constant PROPOSAL-DURATION u1008) ;; ~7 days
(define-constant DISPUTE-REVIEW-PERIOD u432) ;; ~3 days

;; ============================================
;; Data Variables
;; ============================================

(define-data-var contract-owner principal tx-sender)
(define-data-var proposal-counter uint u0)
(define-data-var dispute-counter uint u0)
(define-data-var multisig-counter uint u0)
(define-data-var building-counter uint u0)

;; ============================================
;; Data Maps
;; ============================================

;; Building registry
(define-map buildings
    uint
    {
        name: (string-ascii 100),
        landlord: principal,
        total-units: uint,
        registered-tenants: uint,
        created-at: uint,
        active: bool
    }
)

;; Landlord to buildings mapping
(define-map landlord-buildings principal (list 10 uint))

;; Tenant registry with building association
(define-map tenants
    { building-id: uint, tenant: principal }
    {
        unit-number: (string-ascii 10),
        registered-at: uint,
        voting-weight: uint,
        active: bool
    }
)

;; Proposals for governance voting
(define-map proposals
    uint
    {
        building-id: uint,
        proposer: principal,
        title: (string-ascii 100),
        description: (string-utf8 500),
        proposal-type: uint,
        start-block: uint,
        end-block: uint,
        votes-for: uint,
        votes-against: uint,
        total-voters: uint,
        executed: bool,
        passed: bool
    }
)

;; Vote tracking
(define-map votes
    { proposal-id: uint, voter: principal }
    {
        vote: bool,
        weight: uint,
        voted-at: uint
    }
)

;; Disputes for resolution
(define-map disputes
    uint
    {
        building-id: uint,
        complainant: principal,
        respondent: principal,
        title: (string-ascii 100),
        description: (string-utf8 500),
        status: uint,
        created-at: uint,
        resolved-at: uint,
        resolution-notes: (string-utf8 500),
        mediator: (optional principal)
    }
)

;; Multi-signature coordination actions
(define-map multisig-actions
    uint
    {
        building-id: uint,
        action-type: uint,
        title: (string-ascii 100),
        description: (string-utf8 500),
        initiator: principal,
        required-landlord-sigs: uint,
        required-tenant-sigs: uint,
        landlord-sigs: uint,
        tenant-sigs: uint,
        created-at: uint,
        executed: bool,
        cancelled: bool
    }
)

;; Signature tracking for multisig
(define-map multisig-signatures
    { action-id: uint, signer: principal }
    {
        signed-at: uint,
        is-landlord: bool
    }
)

;; Building mediators (trusted third parties for dispute resolution)
(define-map building-mediators
    { building-id: uint, mediator: principal }
    {
        appointed-at: uint,
        active: bool
    }
)

;; ============================================
;; Private Functions
;; ============================================

(define-private (is-contract-owner)
    (is-eq tx-sender (var-get contract-owner))
)

(define-private (is-building-landlord (building-id uint))
    (match (map-get? buildings building-id)
        building (is-eq tx-sender (get landlord building))
        false
    )
)

(define-private (is-registered-tenant (building-id uint) (tenant principal))
    (match (map-get? tenants { building-id: building-id, tenant: tenant })
        tenant-data (get active tenant-data)
        false
    )
)

(define-private (is-building-mediator (building-id uint) (mediator principal))
    (match (map-get? building-mediators { building-id: building-id, mediator: mediator })
        mediator-data (get active mediator-data)
        false
    )
)

(define-private (calculate-vote-result (proposal-id uint))
    (match (map-get? proposals proposal-id)
        proposal
        (let
            (
                (building-id (get building-id proposal))
                (total-votes (+ (get votes-for proposal) (get votes-against proposal)))
            )
            (match (map-get? buildings building-id)
                building
                (let
                    (
                        (registered-count (get registered-tenants building))
                        (quorum-met (>= (* total-votes u10000) (* registered-count QUORUM-THRESHOLD)))
                        (approval-met (if (> total-votes u0)
                                        (>= (* (get votes-for proposal) u10000) (* total-votes APPROVAL-THRESHOLD))
                                        false))
                    )
                    (and quorum-met approval-met)
                )
                false
            )
        )
        false
    )
)

;; ============================================
;; Public Functions - Building Management
;; ============================================

;; Register a new building (landlord function)
(define-public (register-building (name (string-ascii 100)) (total-units uint))
    (let
        (
            (new-id (+ (var-get building-counter) u1))
            (current-buildings (default-to (list) (map-get? landlord-buildings tx-sender)))
        )
        (asserts! (> total-units u0) ERR-INVALID-INPUT)
        (asserts! (> (len name) u0) ERR-INVALID-INPUT)

        (map-set buildings new-id
            {
                name: name,
                landlord: tx-sender,
                total-units: total-units,
                registered-tenants: u0,
                created-at: stacks-block-height,
                active: true
            }
        )

        (map-set landlord-buildings tx-sender
            (unwrap! (as-max-len? (append current-buildings new-id) u10) ERR-INVALID-INPUT)
        )

        (var-set building-counter new-id)
        (ok new-id)
    )
)

;; Register a tenant (landlord function)
(define-public (register-tenant (building-id uint) (tenant principal) (unit-number (string-ascii 10)))
    (let
        (
            (building (unwrap! (map-get? buildings building-id) ERR-BUILDING-NOT-FOUND))
        )
        (asserts! (is-eq tx-sender (get landlord building)) ERR-NOT-LANDLORD)
        (asserts! (get active building) ERR-BUILDING-NOT-FOUND)
        (asserts! (is-none (map-get? tenants { building-id: building-id, tenant: tenant })) ERR-ALREADY-REGISTERED)

        (map-set tenants
            { building-id: building-id, tenant: tenant }
            {
                unit-number: unit-number,
                registered-at: stacks-block-height,
                voting-weight: u1,
                active: true
            }
        )

        (map-set buildings building-id
            (merge building { registered-tenants: (+ (get registered-tenants building) u1) })
        )

        (ok true)
    )
)

;; Remove a tenant (landlord function)
(define-public (remove-tenant (building-id uint) (tenant principal))
    (let
        (
            (building (unwrap! (map-get? buildings building-id) ERR-BUILDING-NOT-FOUND))
            (tenant-data (unwrap! (map-get? tenants { building-id: building-id, tenant: tenant }) ERR-NOT-REGISTERED))
        )
        (asserts! (is-eq tx-sender (get landlord building)) ERR-NOT-LANDLORD)

        (map-set tenants
            { building-id: building-id, tenant: tenant }
            (merge tenant-data { active: false })
        )

        (map-set buildings building-id
            (merge building { registered-tenants: (- (get registered-tenants building) u1) })
        )

        (ok true)
    )
)

;; Appoint a mediator for dispute resolution
(define-public (appoint-mediator (building-id uint) (mediator principal))
    (let
        (
            (building (unwrap! (map-get? buildings building-id) ERR-BUILDING-NOT-FOUND))
        )
        (asserts! (is-eq tx-sender (get landlord building)) ERR-NOT-LANDLORD)

        (map-set building-mediators
            { building-id: building-id, mediator: mediator }
            {
                appointed-at: stacks-block-height,
                active: true
            }
        )
        (ok true)
    )
)

;; ============================================
;; Public Functions - Governance Proposals
;; ============================================

;; Create a new proposal (tenant function)
(define-public (create-proposal
    (building-id uint)
    (title (string-ascii 100))
    (description (string-utf8 500))
    (proposal-type uint))
    (let
        (
            (new-id (+ (var-get proposal-counter) u1))
        )
        (asserts! (is-registered-tenant building-id tx-sender) ERR-NOT-TENANT)
        (asserts! (> (len title) u0) ERR-INVALID-INPUT)
        (asserts! (and (>= proposal-type PROPOSAL-TYPE-POLICY) (<= proposal-type PROPOSAL-TYPE-RULE-CHANGE)) ERR-INVALID-INPUT)

        (map-set proposals new-id
            {
                building-id: building-id,
                proposer: tx-sender,
                title: title,
                description: description,
                proposal-type: proposal-type,
                start-block: stacks-block-height,
                end-block: (+ stacks-block-height PROPOSAL-DURATION),
                votes-for: u0,
                votes-against: u0,
                total-voters: u0,
                executed: false,
                passed: false
            }
        )

        (var-set proposal-counter new-id)
        (ok new-id)
    )
)

;; Cast a vote on a proposal
(define-public (cast-vote (proposal-id uint) (vote-for bool))
    (let
        (
            (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
            (building-id (get building-id proposal))
            (tenant-data (unwrap! (map-get? tenants { building-id: building-id, tenant: tx-sender }) ERR-NOT-TENANT))
            (vote-weight (get voting-weight tenant-data))
        )
        (asserts! (get active tenant-data) ERR-NOT-TENANT)
        (asserts! (<= stacks-block-height (get end-block proposal)) ERR-PROPOSAL-EXPIRED)
        (asserts! (not (get executed proposal)) ERR-PROPOSAL-EXPIRED)
        (asserts! (is-none (map-get? votes { proposal-id: proposal-id, voter: tx-sender })) ERR-ALREADY-VOTED)

        (map-set votes
            { proposal-id: proposal-id, voter: tx-sender }
            {
                vote: vote-for,
                weight: vote-weight,
                voted-at: stacks-block-height
            }
        )

        (map-set proposals proposal-id
            (merge proposal
                {
                    votes-for: (if vote-for (+ (get votes-for proposal) vote-weight) (get votes-for proposal)),
                    votes-against: (if vote-for (get votes-against proposal) (+ (get votes-against proposal) vote-weight)),
                    total-voters: (+ (get total-voters proposal) u1)
                }
            )
        )

        (ok true)
    )
)

;; Finalize a proposal after voting period ends
(define-public (finalize-proposal (proposal-id uint))
    (let
        (
            (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
            (passed (calculate-vote-result proposal-id))
        )
        (asserts! (> stacks-block-height (get end-block proposal)) ERR-PROPOSAL-ACTIVE)
        (asserts! (not (get executed proposal)) ERR-PROPOSAL-EXPIRED)

        (map-set proposals proposal-id
            (merge proposal
                {
                    executed: true,
                    passed: passed
                }
            )
        )

        (ok passed)
    )
)

;; ============================================
;; Public Functions - Dispute Resolution
;; ============================================

;; File a dispute
(define-public (file-dispute
    (building-id uint)
    (respondent principal)
    (title (string-ascii 100))
    (description (string-utf8 500)))
    (let
        (
            (new-id (+ (var-get dispute-counter) u1))
            (building (unwrap! (map-get? buildings building-id) ERR-BUILDING-NOT-FOUND))
        )
        ;; Complainant must be tenant or landlord
        (asserts! (or
            (is-registered-tenant building-id tx-sender)
            (is-eq tx-sender (get landlord building))
        ) ERR-NOT-AUTHORIZED)
        (asserts! (> (len title) u0) ERR-INVALID-INPUT)

        (map-set disputes new-id
            {
                building-id: building-id,
                complainant: tx-sender,
                respondent: respondent,
                title: title,
                description: description,
                status: DISPUTE-STATUS-OPEN,
                created-at: stacks-block-height,
                resolved-at: u0,
                resolution-notes: u"",
                mediator: none
            }
        )

        (var-set dispute-counter new-id)
        (ok new-id)
    )
)

;; Assign mediator to dispute
(define-public (assign-dispute-mediator (dispute-id uint))
    (let
        (
            (dispute (unwrap! (map-get? disputes dispute-id) ERR-DISPUTE-NOT-FOUND))
            (building-id (get building-id dispute))
        )
        (asserts! (is-building-mediator building-id tx-sender) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status dispute) DISPUTE-STATUS-OPEN) ERR-DISPUTE-RESOLVED)

        (map-set disputes dispute-id
            (merge dispute
                {
                    status: DISPUTE-STATUS-UNDER-REVIEW,
                    mediator: (some tx-sender)
                }
            )
        )

        (ok true)
    )
)

;; Resolve a dispute (mediator or landlord function)
(define-public (resolve-dispute (dispute-id uint) (resolution-notes (string-utf8 500)))
    (let
        (
            (dispute (unwrap! (map-get? disputes dispute-id) ERR-DISPUTE-NOT-FOUND))
            (building-id (get building-id dispute))
        )
        (asserts! (or
            (is-building-mediator building-id tx-sender)
            (is-building-landlord building-id)
        ) ERR-NOT-AUTHORIZED)
        (asserts! (not (is-eq (get status dispute) DISPUTE-STATUS-RESOLVED)) ERR-DISPUTE-RESOLVED)

        (map-set disputes dispute-id
            (merge dispute
                {
                    status: DISPUTE-STATUS-RESOLVED,
                    resolved-at: stacks-block-height,
                    resolution-notes: resolution-notes
                }
            )
        )

        (ok true)
    )
)

;; Escalate a dispute
(define-public (escalate-dispute (dispute-id uint))
    (let
        (
            (dispute (unwrap! (map-get? disputes dispute-id) ERR-DISPUTE-NOT-FOUND))
        )
        (asserts! (or
            (is-eq tx-sender (get complainant dispute))
            (is-eq tx-sender (get respondent dispute))
        ) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status dispute) DISPUTE-STATUS-UNDER-REVIEW) ERR-DISPUTE-RESOLVED)

        (map-set disputes dispute-id
            (merge dispute { status: DISPUTE-STATUS-ESCALATED })
        )

        (ok true)
    )
)

;; ============================================
;; Public Functions - Multi-Sig Coordination
;; ============================================

;; Create a multi-signature action
(define-public (create-multisig-action
    (building-id uint)
    (action-type uint)
    (title (string-ascii 100))
    (description (string-utf8 500))
    (required-landlord-sigs uint)
    (required-tenant-sigs uint))
    (let
        (
            (new-id (+ (var-get multisig-counter) u1))
            (building (unwrap! (map-get? buildings building-id) ERR-BUILDING-NOT-FOUND))
        )
        ;; Only landlord or registered tenants can create multisig actions
        (asserts! (or
            (is-eq tx-sender (get landlord building))
            (is-registered-tenant building-id tx-sender)
        ) ERR-NOT-AUTHORIZED)
        (asserts! (and (>= action-type ACTION-EMERGENCY-MAINTENANCE) (<= action-type ACTION-EVICTION-PROCEEDING)) ERR-INVALID-INPUT)
        (asserts! (> (len title) u0) ERR-INVALID-INPUT)

        (map-set multisig-actions new-id
            {
                building-id: building-id,
                action-type: action-type,
                title: title,
                description: description,
                initiator: tx-sender,
                required-landlord-sigs: required-landlord-sigs,
                required-tenant-sigs: required-tenant-sigs,
                landlord-sigs: u0,
                tenant-sigs: u0,
                created-at: stacks-block-height,
                executed: false,
                cancelled: false
            }
        )

        (var-set multisig-counter new-id)
        (ok new-id)
    )
)

;; Sign a multi-signature action
(define-public (sign-multisig-action (action-id uint))
    (let
        (
            (action (unwrap! (map-get? multisig-actions action-id) ERR-MULTISIG-NOT-FOUND))
            (building-id (get building-id action))
            (building (unwrap! (map-get? buildings building-id) ERR-BUILDING-NOT-FOUND))
            (is-landlord (is-eq tx-sender (get landlord building)))
            (is-tenant (is-registered-tenant building-id tx-sender))
        )
        (asserts! (or is-landlord is-tenant) ERR-NOT-AUTHORIZED)
        (asserts! (not (get executed action)) ERR-MULTISIG-EXECUTED)
        (asserts! (not (get cancelled action)) ERR-MULTISIG-EXECUTED)
        (asserts! (is-none (map-get? multisig-signatures { action-id: action-id, signer: tx-sender })) ERR-ALREADY-SIGNED)

        (map-set multisig-signatures
            { action-id: action-id, signer: tx-sender }
            {
                signed-at: stacks-block-height,
                is-landlord: is-landlord
            }
        )

        (map-set multisig-actions action-id
            (merge action
                {
                    landlord-sigs: (if is-landlord (+ (get landlord-sigs action) u1) (get landlord-sigs action)),
                    tenant-sigs: (if is-tenant (+ (get tenant-sigs action) u1) (get tenant-sigs action))
                }
            )
        )

        (ok true)
    )
)

;; Execute a multi-signature action
(define-public (execute-multisig-action (action-id uint))
    (let
        (
            (action (unwrap! (map-get? multisig-actions action-id) ERR-MULTISIG-NOT-FOUND))
        )
        (asserts! (not (get executed action)) ERR-MULTISIG-EXECUTED)
        (asserts! (not (get cancelled action)) ERR-MULTISIG-EXECUTED)
        (asserts! (>= (get landlord-sigs action) (get required-landlord-sigs action)) ERR-INSUFFICIENT-SIGNATURES)
        (asserts! (>= (get tenant-sigs action) (get required-tenant-sigs action)) ERR-INSUFFICIENT-SIGNATURES)

        (map-set multisig-actions action-id
            (merge action { executed: true })
        )

        (ok true)
    )
)

;; Cancel a multi-signature action (initiator only)
(define-public (cancel-multisig-action (action-id uint))
    (let
        (
            (action (unwrap! (map-get? multisig-actions action-id) ERR-MULTISIG-NOT-FOUND))
        )
        (asserts! (is-eq tx-sender (get initiator action)) ERR-NOT-AUTHORIZED)
        (asserts! (not (get executed action)) ERR-MULTISIG-EXECUTED)

        (map-set multisig-actions action-id
            (merge action { cancelled: true })
        )

        (ok true)
    )
)

;; ============================================
;; Read-Only Functions
;; ============================================

;; Get building information
(define-read-only (get-building (building-id uint))
    (map-get? buildings building-id)
)

;; Get tenant information
(define-read-only (get-tenant (building-id uint) (tenant principal))
    (map-get? tenants { building-id: building-id, tenant: tenant })
)

;; Get proposal information
(define-read-only (get-proposal (proposal-id uint))
    (map-get? proposals proposal-id)
)

;; Get vote information
(define-read-only (get-vote (proposal-id uint) (voter principal))
    (map-get? votes { proposal-id: proposal-id, voter: voter })
)

;; Get dispute information
(define-read-only (get-dispute (dispute-id uint))
    (map-get? disputes dispute-id)
)

;; Get multisig action information
(define-read-only (get-multisig-action (action-id uint))
    (map-get? multisig-actions action-id)
)

;; Get multisig signature information
(define-read-only (get-multisig-signature (action-id uint) (signer principal))
    (map-get? multisig-signatures { action-id: action-id, signer: signer })
)

;; Check if proposal is still active
(define-read-only (is-proposal-active (proposal-id uint))
    (match (map-get? proposals proposal-id)
        proposal (and
            (<= stacks-block-height (get end-block proposal))
            (not (get executed proposal))
        )
        false
    )
)

;; Get proposal vote counts
(define-read-only (get-proposal-votes (proposal-id uint))
    (match (map-get? proposals proposal-id)
        proposal (ok {
            votes-for: (get votes-for proposal),
            votes-against: (get votes-against proposal),
            total-voters: (get total-voters proposal)
        })
        ERR-PROPOSAL-NOT-FOUND
    )
)

;; Check multisig action readiness
(define-read-only (is-multisig-ready (action-id uint))
    (match (map-get? multisig-actions action-id)
        action (and
            (>= (get landlord-sigs action) (get required-landlord-sigs action))
            (>= (get tenant-sigs action) (get required-tenant-sigs action))
            (not (get executed action))
            (not (get cancelled action))
        )
        false
    )
)

;; Get contract statistics
(define-read-only (get-contract-stats)
    {
        total-buildings: (var-get building-counter),
        total-proposals: (var-get proposal-counter),
        total-disputes: (var-get dispute-counter),
        total-multisig-actions: (var-get multisig-counter)
    }
)

;; Check if address is building landlord
(define-read-only (check-is-landlord (building-id uint) (address principal))
    (match (map-get? buildings building-id)
        building (is-eq address (get landlord building))
        false
    )
)

;; Check if address is registered tenant
(define-read-only (check-is-tenant (building-id uint) (address principal))
    (is-registered-tenant building-id address)
)

;; ============================================
;; Admin Functions
;; ============================================

;; Transfer contract ownership
(define-public (transfer-ownership (new-owner principal))
    (begin
        (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
        (var-set contract-owner new-owner)
        (ok true)
    )
)

;; Get contract owner
(define-read-only (get-contract-owner)
    (var-get contract-owner)
)
