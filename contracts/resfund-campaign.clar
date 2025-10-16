;; ResFund Campaign Contract
;; Individual research project funding campaign management

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u1000))
(define-constant ERR-NOT-FOUND (err u1001))
(define-constant ERR-ALREADY-EXISTS (err u1002))
(define-constant ERR-INVALID-AMOUNT (err u1003))
(define-constant ERR-INSUFFICIENT-BALANCE (err u1004))
(define-constant ERR-CAMPAIGN-NOT-ACTIVE (err u1005))
(define-constant ERR-CAMPAIGN-EXPIRED (err u1006))
(define-constant ERR-MILESTONE-NOT-READY (err u1007))
(define-constant ERR-INVALID-STATUS (err u1008))
(define-constant ERR-VALIDATION-FAILED (err u1009))

;; Data Variables
(define-data-var campaign-owner principal tx-sender)
(define-data-var campaign-id uint u0)
(define-data-var funding-goal uint u0)
(define-data-var current-funding uint u0)
(define-data-var campaign-deadline uint u0)
(define-data-var campaign-status (string-ascii 20) "inactive")
(define-data-var total-backers uint u0)
(define-data-var milestone-count uint u0)
(define-data-var completed-milestones uint u0)
(define-data-var last-milestone-completion uint u0)

;; Data Maps
(define-map campaign-info uint {
    title: (string-ascii 200),
    description: (string-ascii 1000),
    research-field: (string-ascii 100),
    researcher-principal: principal,
    funding-goal: uint,
    current-funding: uint,
    deadline: uint,
    created-date: uint,
    status: (string-ascii 20),
    campaign-type: (string-ascii 30),
    milestone-based: bool,
    research-ipfs: (optional (string-ascii 100)),
    progress-percentage: uint,
    success-criteria: (string-ascii 500)
})

(define-map backers principal {
    total-contribution: uint,
    first-contribution-date: uint,
    last-contribution-date: uint,
    contribution-count: uint,
    refund-requested: bool,
    refund-amount: uint,
    reward-tier: (string-ascii 50),
    message: (optional (string-ascii 300))
})

(define-map contributions uint {
    contributor: principal,
    amount: uint,
    contribution-date: uint,
    milestone-id: (optional uint),
    refunded: bool,
    reward-claimed: bool,
    anonymous: bool,
    notes: (optional (string-ascii 200))
})

(define-map milestones uint {
    milestone-id: uint,
    title: (string-ascii 200),
    description: (string-ascii 800),
    funding-amount: uint,
    target-date: uint,
    completion-date: uint,
    status: (string-ascii 20),
    deliverables: (string-ascii 500),
    validation-criteria: (string-ascii 400),
    validator-count: uint,
    required-validations: uint,
    evidence-ipfs: (optional (string-ascii 100))
})

(define-map milestone-validators {milestone-id: uint, validator: principal} {
    validation-score: uint,
    validation-date: uint,
    validation-notes: (string-ascii 500),
    approved: bool,
    stake-amount: uint
})

(define-map progress-updates uint {
    update-id: uint,
    update-date: uint,
    title: (string-ascii 150),
    content: (string-ascii 1000),
    milestone-reference: (optional uint),
    media-ipfs: (optional (string-ascii 100)),
    progress-percentage: uint,
    published-by: principal
})

(define-map refund-requests principal {
    request-date: uint,
    amount-requested: uint,
    reason: (string-ascii 500),
    status: (string-ascii 20),
    processed-date: uint,
    approved-amount: uint,
    processor: (optional principal)
})

(define-map campaign-metrics uint {
    total-page-views: uint,
    unique-visitors: uint,
    conversion-rate: uint,
    average-contribution: uint,
    funding-velocity: uint,
    social-shares: uint,
    last-activity: uint,
    success-score: uint
})

(define-map reward-tiers (string-ascii 50) {
    min-contribution: uint,
    max-backers: uint,
    current-backers: uint,
    reward-description: (string-ascii 300),
    delivery-date: uint,
    digital-only: bool,
    shipping-required: bool
})

;; Public Functions

;; Initialize campaign
(define-public (initialize-campaign 
    (campaign-id-param uint)
    (title (string-ascii 200))
    (description (string-ascii 1000))
    (research-field (string-ascii 100))
    (funding-goal-param uint)
    (deadline uint)
    (campaign-type (string-ascii 30))
    (milestone-based bool))
    (let ((caller tx-sender))
        
        (asserts! (is-eq (var-get campaign-status) "inactive") ERR-ALREADY-EXISTS)
        (asserts! (> funding-goal-param u0) ERR-INVALID-AMOUNT)
        (asserts! (> deadline stacks-block-height) ERR-INVALID-STATUS)
        
        (var-set campaign-owner caller)
        (var-set campaign-id campaign-id-param)
        (var-set funding-goal funding-goal-param)
        (var-set campaign-deadline deadline)
        (var-set campaign-status "active")
        
        (map-set campaign-info campaign-id-param {
            title: title,
            description: description,
            research-field: research-field,
            researcher-principal: caller,
            funding-goal: funding-goal-param,
            current-funding: u0,
            deadline: deadline,
            created-date: stacks-block-height,
            status: "active",
            campaign-type: campaign-type,
            milestone-based: milestone-based,
            research-ipfs: none,
            progress-percentage: u0,
            success-criteria: "Meet funding goal and complete all milestones"
        })
        
        (ok campaign-id-param)
    )
)

;; Add milestone to campaign
(define-public (add-milestone
    (milestone-id uint)
    (title (string-ascii 200))
    (description (string-ascii 800))
    (funding-amount uint)
    (target-date uint)
    (deliverables (string-ascii 500))
    (validation-criteria (string-ascii 400))
    (required-validations uint))
    (let ((caller tx-sender))
        
        (asserts! (is-eq caller (var-get campaign-owner)) ERR-UNAUTHORIZED)
        (asserts! (is-eq (var-get campaign-status) "active") ERR-CAMPAIGN-NOT-ACTIVE)
        (asserts! (> funding-amount u0) ERR-INVALID-AMOUNT)
        (asserts! (> target-date stacks-block-height) ERR-INVALID-STATUS)
        
        (map-set milestones milestone-id {
            milestone-id: milestone-id,
            title: title,
            description: description,
            funding-amount: funding-amount,
            target-date: target-date,
            completion-date: u0,
            status: "pending",
            deliverables: deliverables,
            validation-criteria: validation-criteria,
            validator-count: u0,
            required-validations: required-validations,
            evidence-ipfs: none
        })
        
        (var-set milestone-count (+ (var-get milestone-count) u1))
        (ok milestone-id)
    )
)

;; Contribute to campaign
(define-public (contribute-to-campaign
    (amount uint)
    (milestone-id (optional uint))
    (message (optional (string-ascii 300)))
    (anonymous bool))
    (let ((caller tx-sender)
          (contribution-id (+ (var-get total-backers) u1))
          (current-backer (map-get? backers caller)))
        
        (asserts! (is-eq (var-get campaign-status) "active") ERR-CAMPAIGN-NOT-ACTIVE)
        (asserts! (< stacks-block-height (var-get campaign-deadline)) ERR-CAMPAIGN-EXPIRED)
        (asserts! (> amount u0) ERR-INVALID-AMOUNT)
        
        ;; Update or create backer record
        (match current-backer
            backer
            (map-set backers caller 
                (merge backer {
                    total-contribution: (+ (get total-contribution backer) amount),
                    last-contribution-date: stacks-block-height,
                    contribution-count: (+ (get contribution-count backer) u1)
                }))
            (begin
                (map-set backers caller {
                    total-contribution: amount,
                    first-contribution-date: stacks-block-height,
                    last-contribution-date: stacks-block-height,
                    contribution-count: u1,
                    refund-requested: false,
                    refund-amount: u0,
                    reward-tier: "basic",
                    message: message
                })
                (var-set total-backers (+ (var-get total-backers) u1))
            )
        )
        
        ;; Record individual contribution
        (map-set contributions contribution-id {
            contributor: caller,
            amount: amount,
            contribution-date: stacks-block-height,
            milestone-id: milestone-id,
            refunded: false,
            reward-claimed: false,
            anonymous: anonymous,
            notes: none
        })
        
        ;; Update campaign funding
        (var-set current-funding (+ (var-get current-funding) amount))
        
        ;; Check if funding goal reached
        (if (>= (var-get current-funding) (var-get funding-goal))
            (var-set campaign-status "funded")
            true
        )
        
        (ok contribution-id)
    )
)

;; Complete milestone
(define-public (complete-milestone
    (milestone-id uint)
    (evidence-ipfs (optional (string-ascii 100))))
    (let ((caller tx-sender)
          (milestone-info (unwrap! (map-get? milestones milestone-id) ERR-NOT-FOUND)))
        
        (asserts! (is-eq caller (var-get campaign-owner)) ERR-UNAUTHORIZED)
        (asserts! (is-eq (get status milestone-info) "in-progress") ERR-MILESTONE-NOT-READY)
        
        (map-set milestones milestone-id 
            (merge milestone-info {
                status: "completed",
                completion-date: stacks-block-height,
                evidence-ipfs: evidence-ipfs
            }))
        
        (var-set completed-milestones (+ (var-get completed-milestones) u1))
        (var-set last-milestone-completion stacks-block-height)
        
        ;; Check if all milestones completed
        (if (is-eq (var-get completed-milestones) (var-get milestone-count))
            (var-set campaign-status "completed")
            true
        )
        
        (ok true)
    )
)

;; Validate milestone
(define-public (validate-milestone
    (milestone-id uint)
    (validation-score uint)
    (validation-notes (string-ascii 500))
    (approved bool)
    (stake-amount uint))
    (let ((caller tx-sender)
          (milestone-info (unwrap! (map-get? milestones milestone-id) ERR-NOT-FOUND))
          (validation-key {milestone-id: milestone-id, validator: caller}))
        
        (asserts! (is-eq (get status milestone-info) "completed") ERR-MILESTONE-NOT-READY)
        (asserts! (<= validation-score u10) ERR-INVALID-AMOUNT)
        (asserts! (> stake-amount u0) ERR-INVALID-AMOUNT)
        
        (map-set milestone-validators validation-key {
            validation-score: validation-score,
            validation-date: stacks-block-height,
            validation-notes: validation-notes,
            approved: approved,
            stake-amount: stake-amount
        })
        
        ;; Update milestone validator count
        (map-set milestones milestone-id 
            (merge milestone-info {
                validator-count: (+ (get validator-count milestone-info) u1)
            }))
        
        (ok true)
    )
)

;; Submit progress update
(define-public (submit-progress-update
    (update-id uint)
    (title (string-ascii 150))
    (content (string-ascii 1000))
    (milestone-reference (optional uint))
    (progress-percentage uint))
    (let ((caller tx-sender))
        
        (asserts! (is-eq caller (var-get campaign-owner)) ERR-UNAUTHORIZED)
        (asserts! (<= progress-percentage u100) ERR-INVALID-AMOUNT)
        
        (map-set progress-updates update-id {
            update-id: update-id,
            update-date: stacks-block-height,
            title: title,
            content: content,
            milestone-reference: milestone-reference,
            media-ipfs: none,
            progress-percentage: progress-percentage,
            published-by: caller
        })
        
        (ok update-id)
    )
)

;; Request refund
(define-public (request-refund
    (amount-requested uint)
    (reason (string-ascii 500)))
    (let ((caller tx-sender)
          (backer-info (unwrap! (map-get? backers caller) ERR-NOT-FOUND)))
        
        (asserts! (<= amount-requested (get total-contribution backer-info)) ERR-INVALID-AMOUNT)
        (asserts! (not (get refund-requested backer-info)) ERR-ALREADY-EXISTS)
        (asserts! (or (> stacks-block-height (var-get campaign-deadline))
                     (is-eq (var-get campaign-status) "cancelled")) ERR-CAMPAIGN-NOT-ACTIVE)
        
        (map-set refund-requests caller {
            request-date: stacks-block-height,
            amount-requested: amount-requested,
            reason: reason,
            status: "pending",
            processed-date: u0,
            approved-amount: u0,
            processor: none
        })
        
        ;; Update backer record
        (map-set backers caller 
            (merge backer-info {
                refund-requested: true,
                refund-amount: amount-requested
            }))
        
        (ok true)
    )
)

;; Process refund request (admin only)
(define-public (process-refund
    (backer-principal principal)
    (approved-amount uint)
    (approve bool))
    (let ((caller tx-sender)
          (refund-request (unwrap! (map-get? refund-requests backer-principal) ERR-NOT-FOUND)))
        
        (asserts! (is-eq caller (var-get campaign-owner)) ERR-UNAUTHORIZED)
        (asserts! (is-eq (get status refund-request) "pending") ERR-INVALID-STATUS)
        
        (map-set refund-requests backer-principal 
            (merge refund-request {
                status: (if approve "approved" "rejected"),
                processed-date: stacks-block-height,
                approved-amount: (if approve approved-amount u0),
                processor: (some caller)
            }))
        
        ;; Update campaign funding if approved
        (if approve
            (var-set current-funding (- (var-get current-funding) approved-amount))
            true
        )
        
        (ok approve)
    )
)

;; Set campaign reward tiers
(define-public (set-reward-tier
    (tier-name (string-ascii 50))
    (min-contribution uint)
    (max-backers uint)
    (reward-description (string-ascii 300))
    (delivery-date uint)
    (digital-only bool))
    (let ((caller tx-sender))
        
        (asserts! (is-eq caller (var-get campaign-owner)) ERR-UNAUTHORIZED)
        (asserts! (> min-contribution u0) ERR-INVALID-AMOUNT)
        
        (map-set reward-tiers tier-name {
            min-contribution: min-contribution,
            max-backers: max-backers,
            current-backers: u0,
            reward-description: reward-description,
            delivery-date: delivery-date,
            digital-only: digital-only,
            shipping-required: (not digital-only)
        })
        
        (ok true)
    )
)

;; Read-only Functions

;; Get campaign information
(define-read-only (get-campaign-info)
    (map-get? campaign-info (var-get campaign-id))
)

;; Get campaign statistics
(define-read-only (get-campaign-stats)
    {
        campaign-id: (var-get campaign-id),
        funding-goal: (var-get funding-goal),
        current-funding: (var-get current-funding),
        funding-percentage: (if (> (var-get funding-goal) u0) (/ (* (var-get current-funding) u100) (var-get funding-goal)) u0),
        deadline: (var-get campaign-deadline),
        status: (var-get campaign-status),
        total-backers: (var-get total-backers),
        milestone-count: (var-get milestone-count),
        completed-milestones: (var-get completed-milestones),
        last-activity: (var-get last-milestone-completion)
    }
)

;; Get backer information
(define-read-only (get-backer-info (backer-principal principal))
    (map-get? backers backer-principal)
)

;; Get milestone details
(define-read-only (get-milestone-info (milestone-id uint))
    (map-get? milestones milestone-id)
)

;; Get contribution details
(define-read-only (get-contribution-info (contribution-id uint))
    (map-get? contributions contribution-id)
)

;; Get progress update
(define-read-only (get-progress-update (update-id uint))
    (map-get? progress-updates update-id)
)

;; Get refund request
(define-read-only (get-refund-request (backer-principal principal))
    (map-get? refund-requests backer-principal)
)

;; Get reward tier information
(define-read-only (get-reward-tier (tier-name (string-ascii 50)))
    (map-get? reward-tiers tier-name)
)

;; Check if campaign is funded
(define-read-only (is-campaign-funded)
    (>= (var-get current-funding) (var-get funding-goal))
)

;; Check if campaign is expired
(define-read-only (is-campaign-expired)
    (> stacks-block-height (var-get campaign-deadline))
)

;; Get funding progress percentage
(define-read-only (get-funding-progress)
    (if (> (var-get funding-goal) u0)
        (/ (* (var-get current-funding) u100) (var-get funding-goal))
        u0
    )
)

;; Get days remaining in campaign
(define-read-only (get-days-remaining)
    (if (> (var-get campaign-deadline) stacks-block-height)
        (- (var-get campaign-deadline) stacks-block-height)
        u0
    )
)

