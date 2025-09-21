;; Interstellar Treaty Manager
;; Manages diplomatic agreements between alien civilizations, handles interspecies trade negotiations,
;; and maintains galactic law enforcement protocols with universal jurisdiction.

;; ========================================
;; CONSTANTS
;; ========================================

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_TREATY_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_SIGNED (err u102))
(define-constant ERR_INSUFFICIENT_SIGNATORIES (err u103))
(define-constant ERR_TREATY_EXPIRED (err u104))
(define-constant ERR_INVALID_SPECIES (err u105))
(define-constant ERR_TRADE_NOT_FOUND (err u106))
(define-constant ERR_INSUFFICIENT_RESOURCES (err u107))
(define-constant ERR_ENFORCEMENT_FAILED (err u108))
(define-constant ERR_INVALID_JURISDICTION (err u109))

(define-constant TREATY_STATUS_DRAFT u0)
(define-constant TREATY_STATUS_ACTIVE u1)
(define-constant TREATY_STATUS_EXPIRED u2)
(define-constant TREATY_STATUS_VIOLATED u3)

(define-constant RESOURCE_TYPE_ENERGY u0)
(define-constant RESOURCE_TYPE_MINERALS u1)
(define-constant RESOURCE_TYPE_TECHNOLOGY u2)
(define-constant RESOURCE_TYPE_KNOWLEDGE u3)

;; ========================================
;; DATA STRUCTURES
;; ========================================

;; Treaty structure with comprehensive diplomatic framework
(define-map treaties
    { treaty-id: uint }
    {
        title: (string-ascii 100),
        description: (string-ascii 500),
        creator: principal,
        creation-block: uint,
        expiration-block: uint,
        status: uint,
        required-signatories: uint,
        current-signatories: uint,
        resource-allocation: (list 10 { resource-type: uint, amount: uint, recipient-species: (string-ascii 50) }),
        enforcement-protocol: (string-ascii 200),
        jurisdiction-systems: (list 20 (string-ascii 50)),
        violation-penalties: uint,
        arbitration-council: (list 5 principal)
    }
)

;; Species registry for multi-civilization tracking
(define-map species-registry
    { species-name: (string-ascii 50) }
    {
        home-system: (string-ascii 50),
        representative: principal,
        technology-level: uint,
        population: uint,
        diplomatic-status: uint,
        trade-agreements: (list 20 uint),
        resource-reserves: (list 4 { resource-type: uint, amount: uint }),
        treaty-violations: uint
    }
)

;; Treaty signatures tracking
(define-map treaty-signatures
    { treaty-id: uint, signatory: principal }
    {
        signature-block: uint,
        species-name: (string-ascii 50),
        signature-hash: (buff 32),
        ratification-status: bool
    }
)

;; Trade agreement management
(define-map trade-agreements
    { agreement-id: uint }
    {
        parties: (list 5 (string-ascii 50)),
        trade-routes: (list 10 { from-system: (string-ascii 50), to-system: (string-ascii 50) }),
        resource-exchanges: (list 20 { from-species: (string-ascii 50), to-species: (string-ascii 50), resource-type: uint, amount: uint }),
        duration-blocks: uint,
        creation-block: uint,
        status: uint,
        total-value: uint
    }
)

;; Galactic law enforcement tracking
(define-map enforcement-actions
    { action-id: uint }
    {
        target-species: (string-ascii 50),
        violation-type: uint,
        severity: uint,
        investigating-authority: principal,
        evidence-hash: (buff 32),
        jurisdiction-system: (string-ascii 50),
        penalty-amount: uint,
        resolution-block: uint,
        status: uint
    }
)

;; System jurisdiction mapping
(define-map system-jurisdictions
    { system-name: (string-ascii 50) }
    {
        governing-authority: principal,
        enforcement-level: uint,
        applicable-laws: (list 10 uint),
        patrol-frequency: uint,
        diplomatic-immunity-species: (list 5 (string-ascii 50))
    }
)

;; ========================================
;; DATA VARIABLES
;; ========================================

(define-data-var next-treaty-id uint u1)
(define-data-var next-agreement-id uint u1)
(define-data-var next-action-id uint u1)
(define-data-var galactic-council-members (list 10 principal) (list))
(define-data-var emergency-protocols-active bool false)
(define-data-var universal-currency-rate uint u100)

;; ========================================
;; PRIVATE FUNCTIONS
;; ========================================

(define-private (is-council-member (member principal))
    (is-some (index-of (var-get galactic-council-members) member))
)

(define-private (calculate-treaty-hash (treaty-data (tuple (title (string-ascii 100)) (description (string-ascii 500)))))
    (keccak256 (concat (unwrap-panic (to-consensus-buff? (get title treaty-data))) 
                      (unwrap-panic (to-consensus-buff? (get description treaty-data)))))
)

(define-private (validate-species-exists (species-name (string-ascii 50)))
    (is-some (map-get? species-registry { species-name: species-name }))
)

(define-private (calculate-resource-value (resource-type uint) (amount uint))
    (let ((base-rate (var-get universal-currency-rate)))
        (* amount base-rate (if (is-eq resource-type RESOURCE_TYPE_TECHNOLOGY) u5 u1))
    )
)

(define-private (update-species-violation-count (species-name (string-ascii 50)))
    (let ((species-data (unwrap! (map-get? species-registry { species-name: species-name }) false)))
        (map-set species-registry
            { species-name: species-name }
            (merge species-data { treaty-violations: (+ (get treaty-violations species-data) u1) })
        )
        true
    )
)

;; ========================================
;; PUBLIC FUNCTIONS - TREATY MANAGEMENT
;; ========================================

;; Create new interstellar treaty
(define-public (create-treaty 
    (title (string-ascii 100))
    (description (string-ascii 500))
    (expiration-blocks uint)
    (required-signatories uint)
    (resource-allocation (list 10 { resource-type: uint, amount: uint, recipient-species: (string-ascii 50) }))
    (enforcement-protocol (string-ascii 200))
    (jurisdiction-systems (list 20 (string-ascii 50)))
    (violation-penalties uint)
    (arbitration-council (list 5 principal))
)
    (let 
        (
            (treaty-id (var-get next-treaty-id))
            (creation-block stacks-block-height)
        )
        (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-council-member tx-sender)) ERR_NOT_AUTHORIZED)
        (asserts! (> required-signatories u0) ERR_INSUFFICIENT_SIGNATORIES)
        
        (map-set treaties
            { treaty-id: treaty-id }
            {
                title: title,
                description: description,
                creator: tx-sender,
                creation-block: creation-block,
                expiration-block: (+ creation-block expiration-blocks),
                status: TREATY_STATUS_DRAFT,
                required-signatories: required-signatories,
                current-signatories: u0,
                resource-allocation: resource-allocation,
                enforcement-protocol: enforcement-protocol,
                jurisdiction-systems: jurisdiction-systems,
                violation-penalties: violation-penalties,
                arbitration-council: arbitration-council
            }
        )
        
        (var-set next-treaty-id (+ treaty-id u1))
        (ok treaty-id)
    )
)

;; Sign treaty with species authentication
(define-public (sign-treaty (treaty-id uint) (species-name (string-ascii 50)))
    (let 
        (
            (treaty (unwrap! (map-get? treaties { treaty-id: treaty-id }) ERR_TREATY_NOT_FOUND))
            (species-data (unwrap! (map-get? species-registry { species-name: species-name }) ERR_INVALID_SPECIES))
            (signature-key { treaty-id: treaty-id, signatory: tx-sender })
        )
        (asserts! (is-eq tx-sender (get representative species-data)) ERR_NOT_AUTHORIZED)
        (asserts! (is-none (map-get? treaty-signatures signature-key)) ERR_ALREADY_SIGNED)
        (asserts! (< stacks-block-height (get expiration-block treaty)) ERR_TREATY_EXPIRED)
        
        (map-set treaty-signatures
            signature-key
            {
                signature-block: stacks-block-height,
                species-name: species-name,
                signature-hash: (calculate-treaty-hash { title: (get title treaty), description: (get description treaty) }),
                ratification-status: true
            }
        )
        
        (let ((new-signatory-count (+ (get current-signatories treaty) u1)))
            (map-set treaties
                { treaty-id: treaty-id }
                (merge treaty { 
                    current-signatories: new-signatory-count,
                    status: (if (>= new-signatory-count (get required-signatories treaty)) 
                               TREATY_STATUS_ACTIVE 
                               (get status treaty))
                })
            )
        )
        
        (ok true)
    )
)

;; ========================================
;; PUBLIC FUNCTIONS - SPECIES MANAGEMENT
;; ========================================

;; Register new alien species
(define-public (register-species
    (species-name (string-ascii 50))
    (home-system (string-ascii 50))
    (representative principal)
    (technology-level uint)
    (population uint)
    (resource-reserves (list 4 { resource-type: uint, amount: uint }))
)
    (begin
        (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-council-member tx-sender)) ERR_NOT_AUTHORIZED)
        (asserts! (is-none (map-get? species-registry { species-name: species-name })) ERR_ALREADY_SIGNED)
        
        (map-set species-registry
            { species-name: species-name }
            {
                home-system: home-system,
                representative: representative,
                technology-level: technology-level,
                population: population,
                diplomatic-status: u1,
                trade-agreements: (list),
                resource-reserves: resource-reserves,
                treaty-violations: u0
            }
        )
        
        (ok true)
    )
)

;; ========================================
;; PUBLIC FUNCTIONS - TRADE MANAGEMENT
;; ========================================

;; Create trade agreement between species
(define-public (create-trade-agreement
    (parties (list 5 (string-ascii 50)))
    (trade-routes (list 10 { from-system: (string-ascii 50), to-system: (string-ascii 50) }))
    (resource-exchanges (list 20 { from-species: (string-ascii 50), to-species: (string-ascii 50), resource-type: uint, amount: uint }))
    (duration-blocks uint)
)
    (let 
        (
            (agreement-id (var-get next-agreement-id))
            (total-value (fold + (map calculate-exchange-value resource-exchanges) u0))
        )
        (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-council-member tx-sender)) ERR_NOT_AUTHORIZED)
        
        (map-set trade-agreements
            { agreement-id: agreement-id }
            {
                parties: parties,
                trade-routes: trade-routes,
                resource-exchanges: resource-exchanges,
                duration-blocks: duration-blocks,
                creation-block: stacks-block-height,
                status: TREATY_STATUS_ACTIVE,
                total-value: total-value
            }
        )
        
        (var-set next-agreement-id (+ agreement-id u1))
        (ok agreement-id)
    )
)

(define-private (calculate-exchange-value (exchange { from-species: (string-ascii 50), to-species: (string-ascii 50), resource-type: uint, amount: uint }))
    (calculate-resource-value (get resource-type exchange) (get amount exchange))
)

;; ========================================
;; PUBLIC FUNCTIONS - LAW ENFORCEMENT
;; ========================================

;; Initiate enforcement action for treaty violations
(define-public (initiate-enforcement-action
    (target-species (string-ascii 50))
    (violation-type uint)
    (severity uint)
    (evidence-hash (buff 32))
    (jurisdiction-system (string-ascii 50))
    (penalty-amount uint)
)
    (let ((action-id (var-get next-action-id)))
        (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-council-member tx-sender)) ERR_NOT_AUTHORIZED)
        (asserts! (validate-species-exists target-species) ERR_INVALID_SPECIES)
        
        (map-set enforcement-actions
            { action-id: action-id }
            {
                target-species: target-species,
                violation-type: violation-type,
                severity: severity,
                investigating-authority: tx-sender,
                evidence-hash: evidence-hash,
                jurisdiction-system: jurisdiction-system,
                penalty-amount: penalty-amount,
                resolution-block: u0,
                status: TREATY_STATUS_DRAFT
            }
        )
        
        (var-set next-action-id (+ action-id u1))
        (update-species-violation-count target-species)
        (ok action-id)
    )
)

;; Establish system jurisdiction
(define-public (establish-jurisdiction
    (system-name (string-ascii 50))
    (governing-authority principal)
    (enforcement-level uint)
    (applicable-laws (list 10 uint))
    (patrol-frequency uint)
)
    (begin
        (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-council-member tx-sender)) ERR_NOT_AUTHORIZED)
        
        (map-set system-jurisdictions
            { system-name: system-name }
            {
                governing-authority: governing-authority,
                enforcement-level: enforcement-level,
                applicable-laws: applicable-laws,
                patrol-frequency: patrol-frequency,
                diplomatic-immunity-species: (list)
            }
        )
        
        (ok true)
    )
)

;; ========================================
;; READ-ONLY FUNCTIONS
;; ========================================

(define-read-only (get-treaty (treaty-id uint))
    (map-get? treaties { treaty-id: treaty-id })
)

(define-read-only (get-species-info (species-name (string-ascii 50)))
    (map-get? species-registry { species-name: species-name })
)

(define-read-only (get-trade-agreement (agreement-id uint))
    (map-get? trade-agreements { agreement-id: agreement-id })
)

(define-read-only (get-enforcement-action (action-id uint))
    (map-get? enforcement-actions { action-id: action-id })
)

(define-read-only (get-system-jurisdiction (system-name (string-ascii 50)))
    (map-get? system-jurisdictions { system-name: system-name })
)

(define-read-only (is-treaty-signed (treaty-id uint) (signatory principal))
    (is-some (map-get? treaty-signatures { treaty-id: treaty-id, signatory: signatory }))
)
