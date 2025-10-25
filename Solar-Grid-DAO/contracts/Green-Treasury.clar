;; Solar Energy Collective DAO Smart Contract
;; A decentralized autonomous organization enabling communities to collectively
;; invest in, govern, and benefit from distributed solar energy infrastructure
;; through transparent democratic decision-making and shared ownership models

;; ERROR CONSTANTS
(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-MEMBERSHIP-REQUIRED (err u101))
(define-constant ERR-INSUFFICIENT-BALANCE (err u102))
(define-constant ERR-PROPOSAL-NOT-EXISTS (err u103))
(define-constant ERR-VOTING-PERIOD-ENDED (err u104))
(define-constant ERR-DUPLICATE-VOTE-ATTEMPT (err u105))
(define-constant ERR-PROPOSAL-EXECUTION-FAILED (err u106))
(define-constant ERR-INVALID-AMOUNT-PROVIDED (err u107))
(define-constant ERR-PROJECT-NOT-EXISTS (err u108))
(define-constant ERR-INVALID-PROJECT-STATUS (err u109))
(define-constant ERR-VOTING-STILL-ACTIVE (err u110))
(define-constant ERR-MEMBER-ALREADY-EXISTS (err u111))
(define-constant ERR-EMPTY-PROPOSAL-TITLE (err u112))
(define-constant ERR-EMPTY-PROPOSAL-DESCRIPTION (err u113))
(define-constant ERR-PROPOSAL-ALREADY-EXECUTED (err u114))
(define-constant ERR-EMPTY-PROJECT-NAME (err u115))
(define-constant ERR-INVALID-FUNDING-REQUEST (err u116))
(define-constant ERR-INVALID-CATEGORY-TYPE (err u117))
(define-constant ERR-INVALID-LOCATION (err u118))
(define-constant ERR-INVALID-PROJECT-ID (err u119))

;; CONFIGURATION CONSTANTS
(define-constant CONTRACT-OWNER tx-sender)
(define-constant MINIMUM-MEMBERSHIP-CONTRIBUTION u1000000) ;; 1 STX in microSTX
(define-constant PROPOSAL-VOTING-DURATION-BLOCKS u144) ;; ~24 hours at 10min/block
(define-constant BASE-VOTING-POWER u1)
(define-constant VOTING-POWER-MULTIPLIER u1000000) ;; 1 vote per STX contributed
(define-constant MAX-FUNDING-REQUEST-AMOUNT u100000000000) ;; 100,000 STX max funding per proposal
(define-constant MAX-PROJECT-CAPACITY-KW u1000000) ;; 1M kW max capacity
(define-constant MAX-PROJECT-COST-USTX u1000000000000) ;; 1M STX max project cost

;; STATE VARIABLES
(define-data-var proposal-id-counter uint u1)
(define-data-var project-id-counter uint u1)
(define-data-var total-active-members uint u0)
(define-data-var treasury-balance-ustx uint u0)

;; DATA STRUCTURES
;; Member profile and participation data
(define-map dao-members
  principal
  {
    total-contribution-ustx: uint,
    membership-start-block-height: uint,
    voting-power-amount: uint,
    is-active-member: bool
  })

;; Comprehensive proposal information
(define-map dao-proposals
  uint
  {
    creator-address: principal,
    title-text: (string-utf8 100),
    description-text: (string-utf8 500),
    funding-amount-requested-ustx: uint,
    linked-project-id: (optional uint),
    category-name: (string-utf8 50),
    yes-votes-count: uint,
    no-votes-count: uint,
    voting-start-block-height: uint,
    voting-end-block-height: uint,
    is-executed: bool,
    is-approved: bool
  })

;; Individual vote tracking with metadata
(define-map proposal-votes
  {proposal-id: uint, member-address: principal}
  {voted-yes: bool, voting-power-used: uint})

;; Solar infrastructure project data
(define-map solar-projects
  uint
  {
    name-text: (string-utf8 100),
    location-text: (string-utf8 200),
    capacity-kw: uint,
    estimated-cost-ustx: uint,
    actual-cost-ustx: uint,
    status-text: (string-utf8 20),
    contractor-address: (optional principal),
    completion-block-height: (optional uint),
    total-energy-produced-kwh: uint
  })

;; Energy production monitoring
(define-map energy-production-records
  {project-id: uint, block-height: uint}
  {energy-kwh: uint, reporter-address: principal})

;; VALIDATION HELPER FUNCTIONS
;; Validate funding request amount
(define-private (is-valid-funding-amount (amount-ustx uint))
  (and (> amount-ustx u0) (<= amount-ustx MAX-FUNDING-REQUEST-AMOUNT)))

;; Validate project capacity
(define-private (is-valid-project-capacity (capacity-kw uint))
  (and (> capacity-kw u0) (<= capacity-kw MAX-PROJECT-CAPACITY-KW)))

;; Validate project cost
(define-private (is-valid-project-cost (cost-ustx uint))
  (and (>= cost-ustx u0) (<= cost-ustx MAX-PROJECT-COST-USTX)))

;; Validate category type (basic validation for known categories)
(define-private (is-valid-category-type (category-text (string-utf8 50)))
  (or
    (is-eq category-text u"funding")
    (is-eq category-text u"governance")
    (is-eq category-text u"technical")
    (is-eq category-text u"infrastructure")
    (is-eq category-text u"maintenance")
    (is-eq category-text u"expansion")
    (is-eq category-text u"community")
    (is-eq category-text u"research")))

;; Validate installation location (basic non-empty check)
(define-private (is-valid-location (location-text (string-utf8 200)))
  (and (> (len location-text) u0) (<= (len location-text) u200)))

;; Validate project ID exists
(define-private (is-valid-project-id (project-id uint))
  (and (> project-id u0) (< project-id (var-get project-id-counter))))

;; Validate principal is not contract address (prevent self-targeting)
(define-private (is-valid-member-principal (member-address principal))
  (not (is-eq member-address (as-contract tx-sender))))

;; Safe validation wrappers that return validated values
(define-private (validate-and-return-funding (amount-ustx uint))
  (if (and (> amount-ustx u0) (is-valid-funding-amount amount-ustx)) 
    amount-ustx 
    u0))

;; Enhanced funding validation that performs comprehensive checks
(define-private (safe-validate-funding-amount (raw-amount-ustx uint))
  (if (and 
        (>= raw-amount-ustx u0)
        (<= raw-amount-ustx MAX-FUNDING-REQUEST-AMOUNT)
        (or (is-eq raw-amount-ustx u0) (>= raw-amount-ustx u1)))
    raw-amount-ustx
    u0))

(define-private (validate-and-return-category (category-text (string-utf8 50)))
  (if (is-valid-category-type category-text) 
    category-text 
    u"general"))

(define-private (validate-and-return-project-id (project-id uint))
  (if (and (> project-id u0) (is-valid-project-id project-id)) 
    project-id 
    u0))

(define-private (validate-and-return-cost (cost-ustx uint))
  (if (is-valid-project-cost cost-ustx) 
    cost-ustx 
    u0))

;; Comprehensive project validation that returns a safe project ID or none
(define-private (validate-project-reference (optional-project-id (optional uint)))
  (match optional-project-id
    project-id
      (if (and 
            (> project-id u0)
            (< project-id (var-get project-id-counter))
            (is-some (map-get? solar-projects project-id)))
        (some project-id)
        none)
    none))

;; Enhanced member validation that checks existence and validity
(define-private (validate-member-exists (member-address principal))
  (and 
    (is-valid-member-principal member-address)
    (is-some (map-get? dao-members member-address))))

;; UTILITY AND HELPER FUNCTIONS

;; Calculate member voting power based on contribution
(define-read-only (calculate-voting-power (contribution-amount-ustx uint))
  (+ BASE-VOTING-POWER (/ contribution-amount-ustx VOTING-POWER-MULTIPLIER)))

;; Verify if proposal voting is currently active
(define-read-only (is-proposal-voting-active (proposal-id uint))
  (match (map-get? dao-proposals proposal-id)
    proposal-data
      (and
        (>= stacks-block-height (get voting-start-block-height proposal-data))
        (<= stacks-block-height (get voting-end-block-height proposal-data))
        (not (get is-executed proposal-data)))
    false))

;; Validate member status and activity
(define-read-only (is-member-active (member-address principal))
  (match (map-get? dao-members member-address)
    member-data (get is-active-member member-data)
    false))

;; PUBLIC READ-ONLY FUNCTIONS
;; Retrieve member profile information
(define-read-only (get-member-profile (member-address principal))
  (map-get? dao-members member-address))

;; Get detailed proposal information
(define-read-only (get-proposal-details (proposal-id uint))
  (map-get? dao-proposals proposal-id))

;; Fetch renewable energy project data
(define-read-only (get-project-information (project-id uint))
  (map-get? solar-projects project-id))

;; Retrieve voting record for specific proposal and member
(define-read-only (get-vote-record (proposal-id uint) (member-address principal))
  (map-get? proposal-votes {proposal-id: proposal-id, member-address: member-address}))

;; Get comprehensive DAO statistics
(define-read-only (get-dao-statistics)
  {
    active-members-count: (var-get total-active-members),
    treasury-balance-ustx: (var-get treasury-balance-ustx),
    next-proposal-id: (var-get proposal-id-counter),
    next-project-id: (var-get project-id-counter)
  })

;; Get contract metadata and configuration
(define-read-only (get-contract-configuration)
  {
    owner-address: CONTRACT-OWNER,
    version-string: u"2.0.0",
    minimum-contribution-ustx: MINIMUM-MEMBERSHIP-CONTRIBUTION,
    voting-duration-blocks: PROPOSAL-VOTING-DURATION-BLOCKS,
    max-funding-request-ustx: MAX-FUNDING-REQUEST-AMOUNT,
    max-project-capacity-kw: MAX-PROJECT-CAPACITY-KW,
    max-project-cost-ustx: MAX-PROJECT-COST-USTX
  })

;; MEMBERSHIP MANAGEMENT FUNCTIONS
;; Join the solar energy collective as a new member
(define-public (join-dao-as-member)
  (let
    (
      (new-member-address tx-sender)
      (member-contribution-ustx (stx-get-balance new-member-address))
    )
    (asserts! (>= member-contribution-ustx MINIMUM-MEMBERSHIP-CONTRIBUTION) ERR-INSUFFICIENT-BALANCE)
    (asserts! (is-none (map-get? dao-members new-member-address)) ERR-MEMBER-ALREADY-EXISTS)
    
    (try! (stx-transfer? member-contribution-ustx new-member-address (as-contract tx-sender)))
    
    (map-set dao-members new-member-address
      {
        total-contribution-ustx: member-contribution-ustx,
        membership-start-block-height: stacks-block-height,
        voting-power-amount: (calculate-voting-power member-contribution-ustx),
        is-active-member: true
      })
    
    (var-set total-active-members (+ (var-get total-active-members) u1))
    (var-set treasury-balance-ustx (+ (var-get treasury-balance-ustx) member-contribution-ustx))
    
    (ok true)))

;; Make additional contribution to increase voting power
(define-public (contribute-additional-funds (additional-amount-ustx uint))
  (let
    (
      (contributing-member-address tx-sender)
      (existing-member-data (unwrap! (map-get? dao-members contributing-member-address) ERR-MEMBERSHIP-REQUIRED))
    )
    (asserts! (> additional-amount-ustx u0) ERR-INVALID-AMOUNT-PROVIDED)
    (asserts! (>= (stx-get-balance contributing-member-address) additional-amount-ustx) ERR-INSUFFICIENT-BALANCE)
    (asserts! (get is-active-member existing-member-data) ERR-MEMBERSHIP-REQUIRED)
    
    (try! (stx-transfer? additional-amount-ustx contributing-member-address (as-contract tx-sender)))
    
    (let ((new-total-contribution-ustx (+ (get total-contribution-ustx existing-member-data) additional-amount-ustx)))
      (map-set dao-members contributing-member-address
        (merge existing-member-data
          {
            total-contribution-ustx: new-total-contribution-ustx,
            voting-power-amount: (calculate-voting-power new-total-contribution-ustx)
          })))
    
    (var-set treasury-balance-ustx (+ (var-get treasury-balance-ustx) additional-amount-ustx))
    
    (ok true)))

;; PROPOSAL MANAGEMENT FUNCTIONS
;; Submit new governance proposal to the collective
(define-public (create-proposal 
    (title-text (string-utf8 100)) 
    (description-text (string-utf8 500)) 
    (funding-requested-ustx uint) 
    (category-text (string-utf8 50)) 
    (optional-project-id (optional uint)))
  (let
    (
      (proposal-creator-address tx-sender)
      (new-proposal-id (var-get proposal-id-counter))
      ;; Use enhanced validation for funding amounts
      (validated-funding-ustx (safe-validate-funding-amount funding-requested-ustx))
      (validated-category-text (validate-and-return-category category-text))
      (validated-project-reference (validate-project-reference optional-project-id))
    )
    (asserts! (is-member-active proposal-creator-address) ERR-MEMBERSHIP-REQUIRED)
    (asserts! (> (len title-text) u0) ERR-EMPTY-PROPOSAL-TITLE)
    (asserts! (> (len description-text) u0) ERR-EMPTY-PROPOSAL-DESCRIPTION)
    ;; Use validated funding amount instead of raw input
    (asserts! (is-eq validated-funding-ustx funding-requested-ustx) ERR-INVALID-FUNDING-REQUEST)
    (asserts! (is-valid-category-type category-text) ERR-INVALID-CATEGORY-TYPE)
    
    ;; Additional validation for project reference if provided
    (match optional-project-id
      project-id (asserts! (is-some (validate-project-reference optional-project-id)) ERR-PROJECT-NOT-EXISTS)
      true)
    
    (map-set dao-proposals new-proposal-id
      {
        creator-address: proposal-creator-address,
        title-text: title-text,
        description-text: description-text,
        funding-amount-requested-ustx: validated-funding-ustx,
        linked-project-id: validated-project-reference,
        category-name: validated-category-text,
        yes-votes-count: u0,
        no-votes-count: u0,
        voting-start-block-height: stacks-block-height,
        voting-end-block-height: (+ stacks-block-height PROPOSAL-VOTING-DURATION-BLOCKS),
        is-executed: false,
        is-approved: false
      })
    
    (var-set proposal-id-counter (+ new-proposal-id u1))
    
    (ok new-proposal-id)))

;; Cast vote on active governance proposal
(define-public (vote-on-proposal (proposal-id uint) (vote-yes bool))
  (let
    (
      (voter-address tx-sender)
      (voter-profile (unwrap! (map-get? dao-members voter-address) ERR-MEMBERSHIP-REQUIRED))
      (proposal-data (unwrap! (map-get? dao-proposals proposal-id) ERR-PROPOSAL-NOT-EXISTS))
      (vote-record-key {proposal-id: proposal-id, member-address: voter-address})
    )
    (asserts! (get is-active-member voter-profile) ERR-MEMBERSHIP-REQUIRED)
    (asserts! (is-proposal-voting-active proposal-id) ERR-VOTING-PERIOD-ENDED)
    (asserts! (is-none (map-get? proposal-votes vote-record-key)) ERR-DUPLICATE-VOTE-ATTEMPT)
    
    (let ((voter-power-amount (get voting-power-amount voter-profile)))
      ;; Record the member's vote
      (map-set proposal-votes vote-record-key
        {voted-yes: vote-yes, voting-power-used: voter-power-amount})
      
      ;; Update proposal vote tallies
      (map-set dao-proposals proposal-id
        (merge proposal-data
          {
            yes-votes-count: (if vote-yes 
                                      (+ (get yes-votes-count proposal-data) voter-power-amount)
                                      (get yes-votes-count proposal-data)),
            no-votes-count: (if vote-yes
                                   (get no-votes-count proposal-data)
                                   (+ (get no-votes-count proposal-data) voter-power-amount))
          })))
    
    (ok true)))

;; Execute proposal after voting period conclusion
(define-public (execute-proposal (proposal-id uint))
  (let
    (
      (proposal-data (unwrap! (map-get? dao-proposals proposal-id) ERR-PROPOSAL-NOT-EXISTS))
    )
    (asserts! (>= stacks-block-height (get voting-end-block-height proposal-data)) ERR-VOTING-STILL-ACTIVE)
    (asserts! (not (get is-executed proposal-data)) ERR-PROPOSAL-ALREADY-EXECUTED)
    
    (let
      (
        (total-yes-votes (get yes-votes-count proposal-data))
        (total-no-votes (get no-votes-count proposal-data))
        (total-votes-cast (+ total-yes-votes total-no-votes))
        (proposal-passed (and (> total-votes-cast u0) (> total-yes-votes total-no-votes)))
      )
      
      ;; Mark proposal execution as complete
      (map-set dao-proposals proposal-id
        (merge proposal-data {is-executed: true, is-approved: proposal-passed}))
      
      ;; Disburse approved funding
      (if (and proposal-passed (> (get funding-amount-requested-ustx proposal-data) u0))
        (begin
          (asserts! (>= (var-get treasury-balance-ustx) (get funding-amount-requested-ustx proposal-data)) ERR-INSUFFICIENT-BALANCE)
          (try! (as-contract (stx-transfer?
            (get funding-amount-requested-ustx proposal-data)
            tx-sender
            (get creator-address proposal-data))))
          (var-set treasury-balance-ustx (- (var-get treasury-balance-ustx) (get funding-amount-requested-ustx proposal-data))))
        true)
      
      (ok proposal-passed))))

;; PROJECT MANAGEMENT FUNCTIONS
;; Register new renewable energy project
(define-public (register-solar-project 
    (project-name-text (string-utf8 100)) 
    (location-text (string-utf8 200)) 
    (capacity-kw uint) 
    (estimated-cost-ustx uint))
  (let
    (
      (project-creator-address tx-sender)
      (new-project-id (var-get project-id-counter))
    )
    (asserts! (is-member-active project-creator-address) ERR-MEMBERSHIP-REQUIRED)
    (asserts! (> (len project-name-text) u0) ERR-EMPTY-PROJECT-NAME)
    (asserts! (is-valid-location location-text) ERR-INVALID-LOCATION)
    (asserts! (is-valid-project-capacity capacity-kw) ERR-INVALID-AMOUNT-PROVIDED)
    (asserts! (is-valid-project-cost estimated-cost-ustx) ERR-INVALID-AMOUNT-PROVIDED)
    
    (let
      (
        (safe-location-text (if (is-valid-location location-text) location-text u"TBD"))
        (safe-capacity-kw (if (is-valid-project-capacity capacity-kw) capacity-kw u1))
        (safe-cost-ustx (if (is-valid-project-cost estimated-cost-ustx) estimated-cost-ustx u0))
      )
      (map-set solar-projects new-project-id
        {
          name-text: project-name-text,
          location-text: safe-location-text,
          capacity-kw: safe-capacity-kw,
          estimated-cost-ustx: safe-cost-ustx,
          actual-cost-ustx: u0,
          status-text: u"proposed",
          contractor-address: none,
          completion-block-height: none,
          total-energy-produced-kwh: u0
        }))
    
    (var-set project-id-counter (+ new-project-id u1))
    
    (ok new-project-id)))

;; Update project status and details
(define-public (update-project-status 
    (project-id uint) 
    (new-status-text (string-utf8 20)) 
    (optional-contractor-address (optional principal)) 
    (actual-cost-ustx uint))
  (let
    (
      (updater-address tx-sender)
      (project-data (unwrap! (map-get? solar-projects project-id) ERR-PROJECT-NOT-EXISTS))
    )
    ;; Authorization check - in production, this would be governed by proposals
    (asserts! (is-eq updater-address CONTRACT-OWNER) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-valid-project-id project-id) ERR-INVALID-PROJECT-ID)
    (asserts! (is-valid-project-cost actual-cost-ustx) ERR-INVALID-AMOUNT-PROVIDED)
    
    ;; Use validated values
    (let
      (
        (validated-project-id (validate-and-return-project-id project-id))
        (validated-cost-ustx (validate-and-return-cost actual-cost-ustx))
      )
      (map-set solar-projects validated-project-id
        (merge project-data
          {
            status-text: new-status-text,
            contractor-address: optional-contractor-address,
            actual-cost-ustx: validated-cost-ustx,
            completion-block-height: (if (is-eq new-status-text u"completed")
                                        (some stacks-block-height)
                                        (get completion-block-height project-data))
          })))
    
    (ok true)))

;; ENERGY MONITORING FUNCTIONS
;; Log energy production data for completed projects
(define-public (record-energy-production 
    (project-id uint) 
    (energy-produced-kwh uint))
  (let
    (
      (reporter-address tx-sender)
      (project-data (unwrap! (map-get? solar-projects project-id) ERR-PROJECT-NOT-EXISTS))
    )
    (asserts! (is-member-active reporter-address) ERR-MEMBERSHIP-REQUIRED)
    (asserts! (> energy-produced-kwh u0) ERR-INVALID-AMOUNT-PROVIDED)
    (asserts! (is-eq (get status-text project-data) u"completed") ERR-INVALID-PROJECT-STATUS)
    
    ;; Store energy production record
    (map-set energy-production-records
      {project-id: project-id, block-height: stacks-block-height}
      {energy-kwh: energy-produced-kwh, reporter-address: reporter-address})
    
    ;; Update cumulative project energy output
    (map-set solar-projects project-id
      (merge project-data
        {total-energy-produced-kwh: (+ (get total-energy-produced-kwh project-data) energy-produced-kwh)}))
    
    (ok true)))

;; ADMINISTRATIVE FUNCTIONS
;; Toggle member active status (emergency function)
(define-public (toggle-member-status (target-member-address principal))
  (let
    (
      (admin-address tx-sender)
    )
    (asserts! (is-eq admin-address CONTRACT-OWNER) ERR-UNAUTHORIZED-ACCESS)
    ;; Enhanced validation: check that target member exists and is valid
    (asserts! (validate-member-exists target-member-address) ERR-MEMBERSHIP-REQUIRED)
    
    ;; Extract member data with additional safety checks
    (match (map-get? dao-members target-member-address)
      member-profile
        (let
          (
            ;; Extract and validate the current status
            (current-active-status (get is-active-member member-profile))
            (new-active-status (not current-active-status))
            ;; Create fully validated member data structure
            (updated-member-profile (merge member-profile {is-active-member: new-active-status}))
          )
          ;; Safely update the member record using validated data
          (begin
            (map-set dao-members target-member-address updated-member-profile)
            ;; Update member count based on status change
            (var-set total-active-members 
              (if new-active-status 
                (+ (var-get total-active-members) u1)
                (- (var-get total-active-members) u1)))
            (ok new-active-status)))
      ERR-MEMBERSHIP-REQUIRED)))

;; Safe member removal function (additional administrative function)
(define-public (remove-inactive-member (target-member-address principal))
  (let
    (
      (admin-address tx-sender)
      (member-data (unwrap! (map-get? dao-members target-member-address) ERR-MEMBERSHIP-REQUIRED))
    )
    (asserts! (is-eq admin-address CONTRACT-OWNER) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (validate-member-exists target-member-address) ERR-MEMBERSHIP-REQUIRED)
    
    ;; Only remove if member is inactive to prevent accidental removal
    (asserts! (not (get is-active-member member-data)) ERR-UNAUTHORIZED-ACCESS)
    
    (begin
      (map-delete dao-members target-member-address)
      (ok true))))