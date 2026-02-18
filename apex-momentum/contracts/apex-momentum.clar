;; Apex Momentum - Decentralized Impact Platform;;
;; Core features:
;;   - Dynamic Impact Tokens (DITs): SIP-010-style fungible token
;;   - Decentralized Impact Organizations (DIOs): project structs with milestone funding
;;   - Impact Credit Score: per-principal reputation
;;   - Proof-of-Impact validators: stake, report, and earn rewards
;;   - Milestone-based smart contract funding release

;; CONSTANTS

(define-constant CONTRACT-OWNER tx-sender)

(define-constant ERR-NOT-AUTHORIZED       (err u100))
(define-constant ERR-NOT-FOUND            (err u101))
(define-constant ERR-ALREADY-EXISTS       (err u102))
(define-constant ERR-INSUFFICIENT-FUNDS   (err u103))
(define-constant ERR-INVALID-PARAM        (err u104))
(define-constant ERR-MILESTONE-LOCKED     (err u105))
(define-constant ERR-ALREADY-VALIDATED    (err u106))
(define-constant ERR-NOT-VALIDATOR        (err u107))
(define-constant ERR-DIO-INACTIVE         (err u108))

;; Token economics
(define-constant TOKEN-DECIMALS u6)
(define-constant MAX-SUPPLY u1000000000000000) ;; 1 billion DITs (with 6 decimals)
(define-constant VALIDATOR-STAKE-MIN u1000000) ;; 1 DIT minimum stake
(define-constant VALIDATOR-REWARD-BASE u500000) ;; 0.5 DIT per valid report
(define-constant IMPACT-SCORE-PER-REPORT u10)

;; Milestone status codes
(define-constant MILESTONE-PENDING   u0)
(define-constant MILESTONE-ACTIVE    u1)
(define-constant MILESTONE-VALIDATED u2)
(define-constant MILESTONE-RELEASED  u3)

;; DIO status codes
(define-constant DIO-ACTIVE   u0)
(define-constant DIO-PAUSED   u1)
(define-constant DIO-CLOSED   u2)

;; ============================================================
;; FUNGIBLE TOKEN (DIT)
;; ============================================================

(define-fungible-token dynamic-impact-token MAX-SUPPLY)

;; ============================================================
;; DATA MAPS
;; ============================================================

;; Decentralized Impact Organizations
(define-map DIOs
  { dio-id: uint }
  {
    creator:        principal,
    title:          (string-utf8 100),
    description:    (string-utf8 500),
    category:       (string-ascii 50),   ;; "environment" | "education" | "disaster-relief"
    total-funding:  uint,                ;; in microSTX
    released-funding: uint,
    milestone-count: uint,
    status:         uint,
    created-at:     uint                 ;; block height
  }
)

;; Project milestones (scoped to a DIO)
(define-map Milestones
  { dio-id: uint, milestone-id: uint }
  {
    description:     (string-utf8 300),
    funding-amount:  uint,               ;; microSTX to release on completion
    validator-threshold: uint,           ;; number of validators required to approve
    approval-count:  uint,
    status:          uint,
    target-block:    uint                ;; expected completion block height
  }
)

;; Track which validators have approved a milestone to prevent double-voting
(define-map MilestoneApprovals
  { dio-id: uint, milestone-id: uint, validator: principal }
  { approved: bool }
)

;; Validator registry
(define-map Validators
  { validator: principal }
  {
    staked-amount:   uint,
    reputation:      uint,       ;; 0-100 score
    reports-submitted: uint,
    reports-accepted:  uint,
    registered-at:   uint
  }
)

;; Per-user Impact Credit Score
(define-map ImpactCreditScores
  { user: principal }
  {
    score:            uint,
    projects-backed:  uint,
    validations-done: uint,
    last-updated:     uint
  }
)

;; DIO funding contributions
(define-map Contributions
  { dio-id: uint, contributor: principal }
  { amount: uint }
)

;; Platform config
(define-data-var next-dio-id uint u1)
(define-data-var total-minted uint u0)
(define-data-var platform-paused bool false)

;; ============================================================
;; READ-ONLY HELPERS
;; ============================================================

(define-read-only (get-dio (dio-id uint))
  (map-get? DIOs { dio-id: dio-id })
)

(define-read-only (get-milestone (dio-id uint) (milestone-id uint))
  (map-get? Milestones { dio-id: dio-id, milestone-id: milestone-id })
)

(define-read-only (get-validator (user principal))
  (map-get? Validators { validator: user })
)

(define-read-only (get-impact-score (user principal))
  (map-get? ImpactCreditScores { user: user })
)

(define-read-only (get-contribution (dio-id uint) (contributor principal))
  (map-get? Contributions { dio-id: dio-id, contributor: contributor })
)

(define-read-only (get-dit-balance (user principal))
  (ft-get-balance dynamic-impact-token user)
)

(define-read-only (get-total-supply)
  (ft-get-supply dynamic-impact-token)
)

(define-read-only (get-next-dio-id)
  (var-get next-dio-id)
)

(define-read-only (has-validator-approved (dio-id uint) (milestone-id uint) (validator principal))
  (default-to false
    (get approved
      (map-get? MilestoneApprovals
        { dio-id: dio-id, milestone-id: milestone-id, validator: validator })))
)

;; ============================================================
;; ADMIN FUNCTIONS
;; ============================================================

;; Mint initial DIT supply to platform owner (bootstrap)
(define-public (mint-initial-supply (amount uint) (recipient principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (<= (+ (var-get total-minted) amount) MAX-SUPPLY) ERR-INSUFFICIENT-FUNDS)
    (var-set total-minted (+ (var-get total-minted) amount))
    (ft-mint? dynamic-impact-token amount recipient)
  )
)

(define-public (set-platform-paused (paused bool))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (ok (var-set platform-paused paused))
  )
)

;; ============================================================
;; VALIDATOR REGISTRY
;; ============================================================

;; Register as a Proof-of-Impact validator by staking DIT
(define-public (register-validator (stake-amount uint))
  (begin
    (asserts! (not (var-get platform-paused)) ERR-NOT-AUTHORIZED)
    (asserts! (>= stake-amount VALIDATOR-STAKE-MIN) ERR-INVALID-PARAM)
    (asserts! (is-none (map-get? Validators { validator: tx-sender })) ERR-ALREADY-EXISTS)
    (try! (ft-transfer? dynamic-impact-token stake-amount tx-sender (as-contract tx-sender)))
    (map-set Validators
      { validator: tx-sender }
      {
        staked-amount:    stake-amount,
        reputation:       u50,
        reports-submitted: u0,
        reports-accepted:  u0,
        registered-at:    block-height
      }
    )
    (ok true)
  )
)

;; Unregister and reclaim stake (forfeits any pending rewards)
(define-public (unregister-validator)
  (let (
    (validator-data (unwrap! (map-get? Validators { validator: tx-sender }) ERR-NOT-VALIDATOR))
    (caller tx-sender)
  )
    (let ((stake (get staked-amount validator-data)))
      (map-delete Validators { validator: caller })
      (as-contract (ft-transfer? dynamic-impact-token stake tx-sender caller))
    )
  )
)

;; ============================================================
;; DIO MANAGEMENT
;; ============================================================

;; Create a new Decentralized Impact Organization
(define-public (create-dio
    (title (string-utf8 100))
    (description (string-utf8 500))
    (category (string-ascii 50)))
  (let ((new-id (var-get next-dio-id)))
    (asserts! (not (var-get platform-paused)) ERR-NOT-AUTHORIZED)
    (asserts! (> (len title) u0) ERR-INVALID-PARAM)
    (map-set DIOs
      { dio-id: new-id }
      {
        creator:          tx-sender,
        title:            title,
        description:      description,
        category:         category,
        total-funding:    u0,
        released-funding: u0,
        milestone-count:  u0,
        status:           DIO-ACTIVE,
        created-at:       block-height
      }
    )
    (var-set next-dio-id (+ new-id u1))
    (ok new-id)
  )
)

;; Fund a DIO with an explicit STX amount (microSTX)
(define-public (fund-dio-amount (dio-id uint) (amount uint))
  (let (
    (dio (unwrap! (map-get? DIOs { dio-id: dio-id }) ERR-NOT-FOUND))
    (existing-contribution
      (default-to u0
        (get amount (map-get? Contributions { dio-id: dio-id, contributor: tx-sender }))))
  )
    (asserts! (is-eq (get status dio) DIO-ACTIVE) ERR-DIO-INACTIVE)
    (asserts! (> amount u0) ERR-INVALID-PARAM)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    ;; Update DIO total
    (map-set DIOs { dio-id: dio-id }
      (merge dio { total-funding: (+ (get total-funding dio) amount) }))
    ;; Track contributor
    (map-set Contributions
      { dio-id: dio-id, contributor: tx-sender }
      { amount: (+ existing-contribution amount) })
    ;; Improve contributor's impact credit score
    (update-impact-score tx-sender u0 u0)
    (ok true)
  )
)

;; Add a milestone to a DIO (only creator)
(define-public (add-milestone
    (dio-id uint)
    (description (string-utf8 300))
    (funding-amount uint)
    (validator-threshold uint)
    (target-block uint))
  (let (
    (dio (unwrap! (map-get? DIOs { dio-id: dio-id }) ERR-NOT-FOUND))
    (milestone-id (get milestone-count dio))
  )
    (asserts! (is-eq tx-sender (get creator dio)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status dio) DIO-ACTIVE) ERR-DIO-INACTIVE)
    (asserts! (> validator-threshold u0) ERR-INVALID-PARAM)
    (asserts! (<= funding-amount (- (get total-funding dio) (get released-funding dio))) ERR-INSUFFICIENT-FUNDS)
    (map-set Milestones
      { dio-id: dio-id, milestone-id: milestone-id }
      {
        description:         description,
        funding-amount:      funding-amount,
        validator-threshold: validator-threshold,
        approval-count:      u0,
        status:              MILESTONE-ACTIVE,
        target-block:        target-block
      }
    )
    (map-set DIOs { dio-id: dio-id }
      (merge dio { milestone-count: (+ milestone-id u1) }))
    (ok milestone-id)
  )
)

;; ============================================================
;; PROOF-OF-IMPACT VALIDATION
;; ============================================================

;; Submit a validation report for a milestone
(define-public (submit-validation (dio-id uint) (milestone-id uint) (approved bool))
  (let (
    (validator-data (unwrap! (map-get? Validators { validator: tx-sender }) ERR-NOT-VALIDATOR))
    (milestone (unwrap! (map-get? Milestones { dio-id: dio-id, milestone-id: milestone-id }) ERR-NOT-FOUND))
    (dio (unwrap! (map-get? DIOs { dio-id: dio-id }) ERR-NOT-FOUND))
    (caller tx-sender)
  )
    (asserts! (is-eq (get status dio) DIO-ACTIVE) ERR-DIO-INACTIVE)
    (asserts! (is-eq (get status milestone) MILESTONE-ACTIVE) ERR-MILESTONE-LOCKED)
    (asserts! (not (has-validator-approved dio-id milestone-id caller)) ERR-ALREADY-VALIDATED)

    ;; Record approval
    (map-set MilestoneApprovals
      { dio-id: dio-id, milestone-id: milestone-id, validator: caller }
      { approved: approved })

    ;; Update validator stats
    (map-set Validators { validator: caller }
      (merge validator-data
        {
          reports-submitted: (+ (get reports-submitted validator-data) u1),
          reports-accepted:  (if approved
                               (+ (get reports-accepted validator-data) u1)
                               (get reports-accepted validator-data))
        }))

    ;; If approved, increment approval count and check threshold
    (if approved
      (let ((new-count (+ (get approval-count milestone) u1)))
        (map-set Milestones
          { dio-id: dio-id, milestone-id: milestone-id }
          (merge milestone { approval-count: new-count }))
        ;; Reward the validator with DIT (contract sends to caller)
        (try! (as-contract
          (ft-transfer? dynamic-impact-token VALIDATOR-REWARD-BASE tx-sender caller)))
        ;; Check if threshold met -> mark as validated
        (if (>= new-count (get validator-threshold milestone))
          (begin
            (map-set Milestones
              { dio-id: dio-id, milestone-id: milestone-id }
              (merge milestone { approval-count: new-count, status: MILESTONE-VALIDATED }))
            (ok true)
          )
          (ok true)
        )
      )
      (ok true)
    )
  )
)

;; Release milestone funds after validation (anyone can trigger once validated)
(define-public (release-milestone-funds (dio-id uint) (milestone-id uint))
  (let (
    (milestone (unwrap! (map-get? Milestones { dio-id: dio-id, milestone-id: milestone-id }) ERR-NOT-FOUND))
    (dio (unwrap! (map-get? DIOs { dio-id: dio-id }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq (get status milestone) MILESTONE-VALIDATED) ERR-MILESTONE-LOCKED)
    (let ((payout (get funding-amount milestone)))
      ;; Transfer STX to DIO creator
      (try! (as-contract (stx-transfer? payout tx-sender (get creator dio))))
      ;; Update records
      (map-set Milestones
        { dio-id: dio-id, milestone-id: milestone-id }
        (merge milestone { status: MILESTONE-RELEASED }))
      (map-set DIOs { dio-id: dio-id }
        (merge dio { released-funding: (+ (get released-funding dio) payout) }))
      (ok payout)
    )
  )
)

;; ============================================================
;; IMPACT CREDIT SCORE
;; ============================================================

;; Internal helper: update a user's impact credit score
(define-private (update-impact-score
    (user principal)
    (score-delta uint)
    (validations-delta uint))
  (let (
    (existing (default-to
      { score: u0, projects-backed: u0, validations-done: u0, last-updated: u0 }
      (map-get? ImpactCreditScores { user: user })))
  )
    (map-set ImpactCreditScores { user: user }
      {
        score:            (+ (get score existing) score-delta),
        projects-backed:  (+ (get projects-backed existing) u1),
        validations-done: (+ (get validations-done existing) validations-delta),
        last-updated:     block-height
      }
    )
  )
)

;; Public wrapper: validators call this after accepted reports
(define-public (claim-impact-score-update)
  (begin
    (asserts! (is-some (map-get? Validators { validator: tx-sender })) ERR-NOT-VALIDATOR)
    (update-impact-score tx-sender IMPACT-SCORE-PER-REPORT u1)
    (ok true)
  )
)

;; ============================================================
;; DIT TOKEN TRANSFER (SIP-010 subset)
;; ============================================================

(define-public (transfer-dit (amount uint) (from principal) (to principal) (memo (optional (buff 34))))
  (begin
    (asserts! (is-eq tx-sender from) ERR-NOT-AUTHORIZED)
    (match (ft-transfer? dynamic-impact-token amount from to)
      success (begin
        (print memo)
        (ok true)
      )
      error (err error)
    )
  )
)

;; ============================================================
;; DIO STATUS MANAGEMENT
;; ============================================================

(define-public (close-dio (dio-id uint))
  (let ((dio (unwrap! (map-get? DIOs { dio-id: dio-id }) ERR-NOT-FOUND)))
    (asserts!
      (or (is-eq tx-sender (get creator dio)) (is-eq tx-sender CONTRACT-OWNER))
      ERR-NOT-AUTHORIZED)
    (map-set DIOs { dio-id: dio-id } (merge dio { status: DIO-CLOSED }))
    (ok true)
  )
)

(define-public (pause-dio (dio-id uint))
  (let ((dio (unwrap! (map-get? DIOs { dio-id: dio-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get creator dio)) ERR-NOT-AUTHORIZED)
    (map-set DIOs { dio-id: dio-id } (merge dio { status: DIO-PAUSED }))
    (ok true)
  )
)

(define-public (resume-dio (dio-id uint))
  (let ((dio (unwrap! (map-get? DIOs { dio-id: dio-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get creator dio)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status dio) DIO-PAUSED) ERR-INVALID-PARAM)
    (map-set DIOs { dio-id: dio-id } (merge dio { status: DIO-ACTIVE }))
    (ok true)
  )
)
