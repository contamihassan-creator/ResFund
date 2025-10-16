;; ResFund Factory Contract
;; Research funding campaign creation and management platform

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u900))
(define-constant ERR-NOT-FOUND (err u901))
(define-constant ERR-ALREADY-EXISTS (err u902))
(define-constant ERR-INVALID-AMOUNT (err u903))
(define-constant ERR-INSUFFICIENT-BALANCE (err u904))
(define-constant ERR-CAMPAIGN-EXPIRED (err u905))
(define-constant ERR-CAMPAIGN-ACTIVE (err u906))
(define-constant ERR-INVALID-PARAMETERS (err u907))
(define-constant ERR-MILESTONE-NOT-READY (err u908))

;; Data Variables
(define-data-var next-campaign-id uint u1)
(define-data-var next-researcher-id uint u1)
(define-data-var next-milestone-id uint u1)
(define-data-var platform-admin principal tx-sender)
(define-data-var total-campaigns-created uint u0)
(define-data-var platform-fee-rate uint u250) ;; 2.5% in basis points
(define-data-var min-campaign-amount uint u1000)
(define-data-var max-campaign-duration uint u8760) ;; 1 year in hours

;; Data Maps
(define-map researchers principal {
    researcher-id: uint,
    full-name: (string-ascii 100),
    institution: (string-ascii 200),
    orcid: (optional (string-ascii 50)),
    research-fields: (list 5 (string-ascii 50)),
    reputation-score: uint,
    total-funded: uint,
    successful-campaigns: uint,
    total-campaigns: uint,
    joined-date: uint,
    verified: bool,
    bio: (string-ascii 500),
    contact-info: (string-ascii 200)
})

(define-map research-campaigns uint {
    campaign-id: uint,
    researcher-principal: principal,
    title: (string-ascii 200),
    description: (string-ascii 1000),
    research-field: (string-ascii 50),
    funding-goal: uint,
    current-funding: uint,
    deadline: uint,
    created-date: uint,
    status: (string-ascii 20), ;; draft, active, funded, completed, cancelled, expired
    campaign-type: (string-ascii 30), ;; all-or-nothing, flexible
    peer-reviewed: bool,
    review-score: uint,
    milestone-count: uint,
    completed-milestones: uint,
    ipfs-hash: (optional (string-ascii 100))
})

(define-map campaign-milestones uint {
    milestone-id: uint,
    campaign-id: uint,
    title: (string-ascii 200),
    description: (string-ascii 500),
    funding-amount: uint,
    deadline: uint,
    status: (string-ascii 20), ;; pending, in-progress, completed, failed
    completion-date: uint,
    validation-required: bool,
    validator-count: uint,
    required-validations: uint,
    evidence-ipfs: (optional (string-ascii 100))
})

(define-map campaign-contributions {campaign-id: uint, contributor: principal} {
    contribution-amount: uint,
    contribution-date: uint,
    refunded: bool,
    rewards-claimed: bool,
    message: (optional (string-ascii 300))
})

(define-map reviewer-profiles principal {
    reviewer-id: uint,
    expertise-areas: (list 10 (string-ascii 50)),
    review-count: uint,
    reputation-score: uint,
    stake-amount: uint,
    active: bool,
    joined-date: uint
})

(define-map campaign-reviews uint {
    reviewer-principal: principal,
    campaign-id: uint,
    technical-score: uint,
    feasibility-score: uint,
    impact-score: uint,
    overall-score: uint,
    comments: (string-ascii 1000),
    review-date: uint,
    anonymous: bool
})

(define-map platform-settings (string-ascii 50) {
    setting-value: uint,
    last-updated: uint,
    updated-by: principal,
    description: (string-ascii 200)
})

;; Public Functions

;; Register researcher profile
(define-public (register-researcher
    (full-name (string-ascii 100))
    (institution (string-ascii 200))
    (orcid (optional (string-ascii 50)))
    (research-fields (list 5 (string-ascii 50)))
    (bio (string-ascii 500))
    (contact-info (string-ascii 200)))
    (let ((caller tx-sender)
          (researcher-id (var-get next-researcher-id)))
        
        (asserts! (is-none (map-get? researchers caller)) ERR-ALREADY-EXISTS)
        (asserts! (> (len full-name) u0) ERR-INVALID-PARAMETERS)
        (asserts! (> (len institution) u0) ERR-INVALID-PARAMETERS)
        
        (map-set researchers caller {
            researcher-id: researcher-id,
            full-name: full-name,
            institution: institution,
            orcid: orcid,
            research-fields: research-fields,
            reputation-score: u100,
            total-funded: u0,
            successful-campaigns: u0,
            total-campaigns: u0,
            joined-date: stacks-block-height,
            verified: false,
            bio: bio,
            contact-info: contact-info
        })
        
        (var-set next-researcher-id (+ researcher-id u1))
        (ok researcher-id)
    )
)

;; Create research campaign
(define-public (create-campaign
    (title (string-ascii 200))
    (description (string-ascii 1000))
    (research-field (string-ascii 50))
    (funding-goal uint)
    (duration uint)
    (campaign-type (string-ascii 30))
    (ipfs-hash (optional (string-ascii 100))))
    (let ((caller tx-sender)
          (campaign-id (var-get next-campaign-id))
          (researcher-info (unwrap! (map-get? researchers caller) ERR-NOT-FOUND)))
        
        (asserts! (>= funding-goal (var-get min-campaign-amount)) ERR-INVALID-AMOUNT)
        (asserts! (<= duration (var-get max-campaign-duration)) ERR-INVALID-PARAMETERS)
        (asserts! (or (is-eq campaign-type "all-or-nothing") (is-eq campaign-type "flexible")) ERR-INVALID-PARAMETERS)
        
        (map-set research-campaigns campaign-id {
            campaign-id: campaign-id,
            researcher-principal: caller,
            title: title,
            description: description,
            research-field: research-field,
            funding-goal: funding-goal,
            current-funding: u0,
            deadline: (+ stacks-block-height duration),
            created-date: stacks-block-height,
            status: "draft",
            campaign-type: campaign-type,
            peer-reviewed: false,
            review-score: u0,
            milestone-count: u0,
            completed-milestones: u0,
            ipfs-hash: ipfs-hash
        })
        
        ;; Update researcher stats
        (map-set researchers caller 
            (merge researcher-info {
                total-campaigns: (+ (get total-campaigns researcher-info) u1)
            }))
        
        (var-set next-campaign-id (+ campaign-id u1))
        (var-set total-campaigns-created (+ (var-get total-campaigns-created) u1))
        (ok campaign-id)
    )
)

;; Add milestone to campaign
(define-public (add-milestone
    (campaign-id uint)
    (title (string-ascii 200))
    (description (string-ascii 500))
    (funding-amount uint)
    (deadline uint)
    (validation-required bool)
    (required-validations uint))
    (let ((caller tx-sender)
          (milestone-id (var-get next-milestone-id))
          (campaign-info (unwrap! (map-get? research-campaigns campaign-id) ERR-NOT-FOUND)))
        
        (asserts! (is-eq caller (get researcher-principal campaign-info)) ERR-UNAUTHORIZED)
        (asserts! (is-eq (get status campaign-info) "draft") ERR-CAMPAIGN-ACTIVE)
        (asserts! (> funding-amount u0) ERR-INVALID-AMOUNT)
        (asserts! (> deadline stacks-block-height) ERR-INVALID-PARAMETERS)
        
        (map-set campaign-milestones milestone-id {
            milestone-id: milestone-id,
            campaign-id: campaign-id,
            title: title,
            description: description,
            funding-amount: funding-amount,
            deadline: deadline,
            status: "pending",
            completion-date: u0,
            validation-required: validation-required,
            validator-count: u0,
            required-validations: required-validations,
            evidence-ipfs: none
        })
        
        ;; Update campaign milestone count
        (map-set research-campaigns campaign-id 
            (merge campaign-info {
                milestone-count: (+ (get milestone-count campaign-info) u1)
            }))
        
        (var-set next-milestone-id (+ milestone-id u1))
        (ok milestone-id)
    )
)

;; Launch campaign (make active)
(define-public (launch-campaign (campaign-id uint))
    (let ((caller tx-sender)
          (campaign-info (unwrap! (map-get? research-campaigns campaign-id) ERR-NOT-FOUND)))
        
        (asserts! (is-eq caller (get researcher-principal campaign-info)) ERR-UNAUTHORIZED)
        (asserts! (is-eq (get status campaign-info) "draft") ERR-CAMPAIGN-ACTIVE)
        (asserts! (> (get milestone-count campaign-info) u0) ERR-INVALID-PARAMETERS)
        
        (map-set research-campaigns campaign-id 
            (merge campaign-info {status: "active"}))
        
        (ok true)
    )
)

;; Contribute to campaign
(define-public (contribute-to-campaign (campaign-id uint) (amount uint) (message (optional (string-ascii 300))))
    (let ((caller tx-sender)
          (campaign-info (unwrap! (map-get? research-campaigns campaign-id) ERR-NOT-FOUND))
          (contribution-key {campaign-id: campaign-id, contributor: caller})
          (existing-contribution (map-get? campaign-contributions contribution-key)))
        
        (asserts! (is-eq (get status campaign-info) "active") ERR-CAMPAIGN-ACTIVE)
        (asserts! (< stacks-block-height (get deadline campaign-info)) ERR-CAMPAIGN-EXPIRED)
        (asserts! (> amount u0) ERR-INVALID-AMOUNT)
        (asserts! (not (is-eq caller (get researcher-principal campaign-info))) ERR-UNAUTHORIZED)
        
        ;; Update or create contribution record
        (match existing-contribution
            contrib 
            (map-set campaign-contributions contribution-key 
                (merge contrib {
                    contribution-amount: (+ (get contribution-amount contrib) amount),
                    contribution-date: stacks-block-height
                }))
            (map-set campaign-contributions contribution-key {
                contribution-amount: amount,
                contribution-date: stacks-block-height,
                refunded: false,
                rewards-claimed: false,
                message: message
            })
        )
        
        ;; Update campaign funding
        (map-set research-campaigns campaign-id 
            (merge campaign-info {
                current-funding: (+ (get current-funding campaign-info) amount)
            }))
        
        ;; Check if funding goal reached
        (let ((new-funding (+ (get current-funding campaign-info) amount)))
            (if (>= new-funding (get funding-goal campaign-info))
                (map-set research-campaigns campaign-id 
                    (merge campaign-info {
                        current-funding: new-funding,
                        status: "funded"
                    }))
                true
            )
        )
        
        (ok true)
    )
)

;; Read-only Functions

;; Get researcher profile
(define-read-only (get-researcher (researcher-principal principal))
    (map-get? researchers researcher-principal)
)

;; Get campaign details
(define-read-only (get-campaign (campaign-id uint))
    (map-get? research-campaigns campaign-id)
)

;; Get milestone details
(define-read-only (get-milestone (milestone-id uint))
    (map-get? campaign-milestones milestone-id)
)

;; Get contribution details
(define-read-only (get-contribution (campaign-id uint) (contributor principal))
    (map-get? campaign-contributions {campaign-id: campaign-id, contributor: contributor})
)

;; Get platform statistics
(define-read-only (get-platform-stats)
    {
        total-campaigns: (var-get total-campaigns-created),
        next-campaign-id: (var-get next-campaign-id),
        platform-fee-rate: (var-get platform-fee-rate),
        min-campaign-amount: (var-get min-campaign-amount)
    }
)

