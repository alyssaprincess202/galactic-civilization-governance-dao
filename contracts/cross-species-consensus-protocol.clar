;; Cross-Species Consensus Protocol
;; Enables democratic participation from diverse alien species with different cognitive structures,
;; manages voting systems that account for varying lifespans and temporal perceptions,
;; and ensures fair representation across the galactic community.

;; ========================================
;; CONSTANTS
;; ========================================

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u200))
(define-constant ERR_PROPOSAL_NOT_FOUND (err u201))
(define-constant ERR_ALREADY_VOTED (err u202))
(define-constant ERR_VOTING_CLOSED (err u203))
(define-constant ERR_INVALID_VOTE_TYPE (err u204))
(define-constant ERR_SPECIES_NOT_REGISTERED (err u205))
(define-constant ERR_INSUFFICIENT_QUORUM (err u206))
(define-constant ERR_CONSENSUS_NOT_REACHED (err u207))
(define-constant ERR_INVALID_TIME_DILATION (err u208))
(define-constant ERR_COGNITIVE_MISMATCH (err u209))

(define-constant PROPOSAL_STATUS_ACTIVE u0)
(define-constant PROPOSAL_STATUS_PASSED u1)
(define-constant PROPOSAL_STATUS_FAILED u2)
(define-constant PROPOSAL_STATUS_EXPIRED u3)

(define-constant VOTE_TYPE_YES u1)
(define-constant VOTE_TYPE_NO u2)
(define-constant VOTE_TYPE_ABSTAIN u3)
(define-constant VOTE_TYPE_TEMPORAL_DEFER u4)

(define-constant CONSENSUS_TYPE_SIMPLE_MAJORITY u0)
(define-constant CONSENSUS_TYPE_SUPER_MAJORITY u1)
(define-constant CONSENSUS_TYPE_UNANIMOUS u2)
(define-constant CONSENSUS_TYPE_SPECIES_WEIGHTED u3)

(define-constant COGNITIVE_TYPE_LOGICAL u0)
(define-constant COGNITIVE_TYPE_INTUITIVE u1)
(define-constant COGNITIVE_TYPE_COLLECTIVE u2)
(define-constant COGNITIVE_TYPE_QUANTUM u3)

;; ========================================
;; DATA STRUCTURES
;; ========================================

;; Proposal management with multi-species considerations
(define-map proposals
    { proposal-id: uint }
    {
        title: (string-ascii 100),
        description: (string-ascii 1000),
        proposer: principal,
        creation-block: uint,
        voting-end-block: uint,
        consensus-type: uint,
        required-quorum: uint,
        current-participation: uint,
        yes-votes: uint,
        no-votes: uint,
        abstain-votes: uint,
        temporal-defers: uint,
        species-votes: (list 20 { species-name: (string-ascii 50), vote-weight: uint, vote-type: uint }),
        cognitive-compatibility: (list 4 { cognitive-type: uint, support-level: uint }),
        temporal-adjustments: (list 10 { species-name: (string-ascii 50), time-dilation-factor: uint }),
        status: uint,
        execution-parameters: (string-ascii 500)
    }
)

;; Species representation and voting weights
(define-map species-representation
    { species-name: (string-ascii 50) }
    {
        representative: principal,
        population-factor: uint,
        technological-weight: uint,
        diplomatic-standing: uint,
        cognitive-profile: uint,
        temporal-perception: uint,
        voting-power: uint,
        historical-participation: uint,
        cultural-diversity-bonus: uint,
        last-vote-block: uint
    }
)

;; Individual votes with temporal and cognitive tracking
(define-map votes
    { proposal-id: uint, voter: principal }
    {
        species-name: (string-ascii 50),
        vote-type: uint,
        vote-weight: uint,
        voting-block: uint,
        temporal-adjustment: uint,
        cognitive-reasoning: (string-ascii 200),
        delegation-chain: (list 5 principal),
        conviction-strength: uint
    }
)

;; Temporal synchronization for long-lived species
(define-map temporal-synchronization
    { sync-id: uint }
    {
        reference-species: (string-ascii 50),
        participating-species: (list 15 (string-ascii 50)),
        sync-factor: uint,
        base-timeframe: uint,
        adjusted-timeframes: (list 15 { species-name: (string-ascii 50), adjusted-blocks: uint }),
        sync-status: uint,
        coordinator: principal
    }
)

;; Cognitive compatibility matrix
(define-map cognitive-compatibility
    { compatibility-id: uint }
    {
        cognitive-types: (list 4 uint),
        compatibility-score: uint,
        translation-protocol: (string-ascii 100),
        mediation-required: bool,
        successful-interactions: uint,
        conflict-resolutions: uint
    }
)

;; Delegation and representation chains
(define-map delegations
    { delegator: principal, delegatee: principal }
    {
        delegation-type: uint,
        scope-proposals: (list 10 uint),
        expiration-block: uint,
        delegation-weight: uint,
        species-context: (string-ascii 50),
        revocable: bool
    }
)

;; ========================================
;; DATA VARIABLES
;; ========================================

(define-data-var next-proposal-id uint u1)
(define-data-var next-sync-id uint u1)
(define-data-var next-compatibility-id uint u1)
(define-data-var galactic-senate-members (list 20 principal) (list))
(define-data-var minimum-quorum-percentage uint u60)
(define-data-var temporal-sync-active bool false)
(define-data-var democratic-participation-rate uint u0)

;; ========================================
;; PRIVATE FUNCTIONS
;; ========================================

(define-private (is-senate-member (member principal))
    (is-some (index-of (var-get galactic-senate-members) member))
)

(define-private (calculate-species-voting-power (species-name (string-ascii 50)))
    (let ((species-data (unwrap! (map-get? species-representation { species-name: species-name }) u0)))
        (+ 
            (get population-factor species-data)
            (get technological-weight species-data)
            (get diplomatic-standing species-data)
            (get cultural-diversity-bonus species-data)
        )
    )
)

(define-private (apply-temporal-adjustment (base-blocks uint) (species-name (string-ascii 50)))
    (let ((species-data (unwrap! (map-get? species-representation { species-name: species-name }) base-blocks)))
        (let ((temporal-factor (get temporal-perception species-data)))
            (if (> temporal-factor u100)
                (* base-blocks (/ temporal-factor u100))
                (/ base-blocks (/ u100 temporal-factor))
            )
        )
    )
)

(define-private (check-cognitive-compatibility (cognitive-type-1 uint) (cognitive-type-2 uint))
    (if (is-eq cognitive-type-1 cognitive-type-2)
        u100
        (if (is-eq cognitive-type-1 u0)
            (if (is-eq cognitive-type-2 u3) u80 u60) ;; Logical with Quantum high, others medium
            (if (is-eq cognitive-type-1 u1)
                (if (is-eq cognitive-type-2 u2) u90 u50) ;; Intuitive with Collective high
                (if (is-eq cognitive-type-1 u2)
                    (if (is-eq cognitive-type-2 u1) u90 u70) ;; Collective with Intuitive high
                    (if (is-eq cognitive-type-1 u3)
                        (if (is-eq cognitive-type-2 u0) u80 u40) ;; Quantum with Logical high
                        u0 ;; Default
                    )
                )
            )
        )
    )
)

(define-private (calculate-consensus-threshold (consensus-type uint) (total-participants uint))
    (if (is-eq consensus-type u0)
        (/ (* total-participants u51) u100) ;; Simple majority (51%)
        (if (is-eq consensus-type u1)
            (/ (* total-participants u67) u100) ;; Super majority (67%)
            (if (is-eq consensus-type u2)
                total-participants ;; Unanimous (100%)
                (if (is-eq consensus-type u3)
                    (/ (* total-participants u60) u100) ;; Species-weighted (60%)
                    (/ total-participants u2) ;; Default to 50%
                )
            )
        )
    )
)

(define-private (update-participation-rate (new-votes uint) (total-eligible uint))
    (let ((current-rate (var-get democratic-participation-rate)))
        (let ((new-rate (if (> total-eligible u0) (/ (* new-votes u100) total-eligible) u0)))
            (var-set democratic-participation-rate (/ (+ current-rate new-rate) u2))
            new-rate
        )
    )
)

;; ========================================
;; PUBLIC FUNCTIONS - PROPOSAL MANAGEMENT
;; ========================================

;; Create new governance proposal
(define-public (create-proposal
    (title (string-ascii 100))
    (description (string-ascii 1000))
    (voting-duration-blocks uint)
    (consensus-type uint)
    (required-quorum uint)
    (execution-parameters (string-ascii 500))
    (temporal-adjustments (list 10 { species-name: (string-ascii 50), time-dilation-factor: uint }))
)
    (let 
        (
            (proposal-id (var-get next-proposal-id))
            (voting-end (+ stacks-block-height voting-duration-blocks))
        )
        (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-senate-member tx-sender)) ERR_NOT_AUTHORIZED)
        (asserts! (< consensus-type u4) ERR_INVALID_VOTE_TYPE)
        
        (map-set proposals
            { proposal-id: proposal-id }
            {
                title: title,
                description: description,
                proposer: tx-sender,
                creation-block: stacks-block-height,
                voting-end-block: voting-end,
                consensus-type: consensus-type,
                required-quorum: required-quorum,
                current-participation: u0,
                yes-votes: u0,
                no-votes: u0,
                abstain-votes: u0,
                temporal-defers: u0,
                species-votes: (list),
                cognitive-compatibility: (list),
                temporal-adjustments: temporal-adjustments,
                status: PROPOSAL_STATUS_ACTIVE,
                execution-parameters: execution-parameters
            }
        )
        
        (var-set next-proposal-id (+ proposal-id u1))
        (ok proposal-id)
    )
)

;; Cast vote with species and temporal considerations
(define-public (cast-vote
    (proposal-id uint)
    (vote-type uint)
    (species-name (string-ascii 50))
    (cognitive-reasoning (string-ascii 200))
    (conviction-strength uint)
)
    (let 
        (
            (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR_PROPOSAL_NOT_FOUND))
            (species-data (unwrap! (map-get? species-representation { species-name: species-name }) ERR_SPECIES_NOT_REGISTERED))
            (vote-key { proposal-id: proposal-id, voter: tx-sender })
            (voting-power (calculate-species-voting-power species-name))
        )
        (asserts! (is-eq tx-sender (get representative species-data)) ERR_NOT_AUTHORIZED)
        (asserts! (is-none (map-get? votes vote-key)) ERR_ALREADY_VOTED)
        (asserts! (< stacks-block-height (get voting-end-block proposal)) ERR_VOTING_CLOSED)
        (asserts! (and (>= vote-type VOTE_TYPE_YES) (<= vote-type VOTE_TYPE_TEMPORAL_DEFER)) ERR_INVALID_VOTE_TYPE)
        
        ;; Apply temporal adjustment if necessary
        (let ((temporal-factor (apply-temporal-adjustment u100 species-name)))
            (let ((adjusted-weight (/ (* voting-power temporal-factor) u100)))
                (map-set votes
                    vote-key
                    {
                        species-name: species-name,
                        vote-type: vote-type,
                        vote-weight: adjusted-weight,
                        voting-block: stacks-block-height,
                        temporal-adjustment: temporal-factor,
                        cognitive-reasoning: cognitive-reasoning,
                        delegation-chain: (list),
                        conviction-strength: conviction-strength
                    }
                )
                
                ;; Update proposal vote tallies
                (let 
                    (
                        (updated-proposal
                            (merge proposal
                                {
                                    current-participation: (+ (get current-participation proposal) u1),
                                    yes-votes: (if (is-eq vote-type VOTE_TYPE_YES) 
                                                  (+ (get yes-votes proposal) adjusted-weight) 
                                                  (get yes-votes proposal)),
                                    no-votes: (if (is-eq vote-type VOTE_TYPE_NO) 
                                                 (+ (get no-votes proposal) adjusted-weight) 
                                                 (get no-votes proposal)),
                                    abstain-votes: (if (is-eq vote-type VOTE_TYPE_ABSTAIN) 
                                                     (+ (get abstain-votes proposal) adjusted-weight) 
                                                     (get abstain-votes proposal)),
                                    temporal-defers: (if (is-eq vote-type VOTE_TYPE_TEMPORAL_DEFER) 
                                                       (+ (get temporal-defers proposal) adjusted-weight) 
                                                       (get temporal-defers proposal))
                                }
                            )
                        )
                    )
                    (map-set proposals { proposal-id: proposal-id } updated-proposal)
                )
                
                ;; Update species last vote block
                (map-set species-representation
                    { species-name: species-name }
                    (merge species-data { last-vote-block: stacks-block-height })
                )
                
                (ok adjusted-weight)
            )
        )
    )
)

;; ========================================
;; PUBLIC FUNCTIONS - SPECIES MANAGEMENT
;; ========================================

;; Register species for democratic participation
(define-public (register-species-for-voting
    (species-name (string-ascii 50))
    (representative principal)
    (population-factor uint)
    (technological-weight uint)
    (cognitive-profile uint)
    (temporal-perception uint)
    (cultural-diversity-bonus uint)
)
    (begin
        (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-senate-member tx-sender)) ERR_NOT_AUTHORIZED)
        (asserts! (< cognitive-profile u4) ERR_COGNITIVE_MISMATCH)
        
        (let ((voting-power (+ population-factor technological-weight cultural-diversity-bonus)))
            (map-set species-representation
                { species-name: species-name }
                {
                    representative: representative,
                    population-factor: population-factor,
                    technological-weight: technological-weight,
                    diplomatic-standing: u100,
                    cognitive-profile: cognitive-profile,
                    temporal-perception: temporal-perception,
                    voting-power: voting-power,
                    historical-participation: u0,
                    cultural-diversity-bonus: cultural-diversity-bonus,
                    last-vote-block: u0
                }
            )
        )
        
        (ok true)
    )
)

;; ========================================
;; PUBLIC FUNCTIONS - CONSENSUS RESOLUTION
;; ========================================

;; Finalize proposal and determine consensus
(define-public (finalize-proposal (proposal-id uint))
    (let ((proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR_PROPOSAL_NOT_FOUND)))
        (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-senate-member tx-sender) (is-eq tx-sender (get proposer proposal))) ERR_NOT_AUTHORIZED)
        (asserts! (>= stacks-block-height (get voting-end-block proposal)) ERR_VOTING_CLOSED)
        (asserts! (is-eq (get status proposal) PROPOSAL_STATUS_ACTIVE) ERR_PROPOSAL_NOT_FOUND)
        
        (let 
            (
                (total-votes (+ (+ (get yes-votes proposal) (get no-votes proposal)) (get abstain-votes proposal)))
                (quorum-met (>= (get current-participation proposal) (get required-quorum proposal)))
                (consensus-threshold (calculate-consensus-threshold (get consensus-type proposal) total-votes))
                (yes-percentage (if (> total-votes u0) (/ (* (get yes-votes proposal) u100) total-votes) u0))
            )
            (asserts! quorum-met ERR_INSUFFICIENT_QUORUM)
            
            (let 
                (
                    (consensus-reached (>= (get yes-votes proposal) consensus-threshold))
                    (new-status (if consensus-reached PROPOSAL_STATUS_PASSED PROPOSAL_STATUS_FAILED))
                )
                (map-set proposals
                    { proposal-id: proposal-id }
                    (merge proposal { status: new-status })
                )
                
                ;; Update democratic participation rate
                (update-participation-rate (get current-participation proposal) (get required-quorum proposal))
                
                (ok { consensus-reached: consensus-reached, yes-percentage: yes-percentage, total-votes: total-votes })
            )
        )
    )
)

;; ========================================
;; PUBLIC FUNCTIONS - TEMPORAL SYNC
;; ========================================

;; Create temporal synchronization session
(define-public (create-temporal-sync
    (reference-species (string-ascii 50))
    (participating-species (list 15 (string-ascii 50)))
    (base-timeframe uint)
)
    (let ((sync-id (var-get next-sync-id)))
        (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-senate-member tx-sender)) ERR_NOT_AUTHORIZED)
        
        (map-set temporal-synchronization
            { sync-id: sync-id }
            {
                reference-species: reference-species,
                participating-species: participating-species,
                sync-factor: u100,
                base-timeframe: base-timeframe,
                adjusted-timeframes: (list),
                sync-status: PROPOSAL_STATUS_ACTIVE,
                coordinator: tx-sender
            }
        )
        
        (var-set next-sync-id (+ sync-id u1))
        (var-set temporal-sync-active true)
        (ok sync-id)
    )
)

;; ========================================
;; READ-ONLY FUNCTIONS
;; ========================================

(define-read-only (get-proposal (proposal-id uint))
    (map-get? proposals { proposal-id: proposal-id })
)

(define-read-only (get-species-representation (species-name (string-ascii 50)))
    (map-get? species-representation { species-name: species-name })
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
    (map-get? votes { proposal-id: proposal-id, voter: voter })
)

(define-read-only (get-temporal-sync (sync-id uint))
    (map-get? temporal-synchronization { sync-id: sync-id })
)

(define-read-only (get-democratic-participation-rate)
    (var-get democratic-participation-rate)
)

(define-read-only (calculate-voting-power (species-name (string-ascii 50)))
    (calculate-species-voting-power species-name)
)

(define-read-only (check-quorum (proposal-id uint))
    (let ((proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) (err u404))))
        (ok (>= (get current-participation proposal) (get required-quorum proposal)))
    )
)
