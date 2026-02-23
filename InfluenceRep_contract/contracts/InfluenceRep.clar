;; InfluenceRep
;; Influencer authenticity oracle with follower verification
;; and on-chain engagement transparency metrics.

;; ============================================================
;; CONSTANTS
;; ============================================================

(define-constant CONTRACT-OWNER tx-sender)

;; Error codes
(define-constant ERR-NOT-OWNER             (err u100))
(define-constant ERR-NOT-ORACLE            (err u101))
(define-constant ERR-ALREADY-REGISTERED   (err u102))
(define-constant ERR-NOT-REGISTERED       (err u103))
(define-constant ERR-ALREADY-ORACLE       (err u104))
(define-constant ERR-ORACLE-NOT-FOUND     (err u105))
(define-constant ERR-INVALID-PLATFORM     (err u106))
(define-constant ERR-INVALID-SCORE        (err u107))
(define-constant ERR-INVALID-PARAMS       (err u108))
(define-constant ERR-ALREADY-VERIFIED     (err u109))
(define-constant ERR-NOT-VERIFIED         (err u110))
(define-constant ERR-REPORT-NOT-FOUND     (err u111))
(define-constant ERR-SELF-VERIFY          (err u112))
(define-constant ERR-COOLDOWN-ACTIVE      (err u113))
(define-constant ERR-INSUFFICIENT-STAKE   (err u114))
(define-constant ERR-ALREADY-DISPUTED     (err u115))
(define-constant ERR-DISPUTE-NOT-FOUND    (err u116))
(define-constant ERR-UNAUTHORIZED         (err u117))

;; Platform identifiers
(define-constant PLATFORM-TWITTER   u1)
(define-constant PLATFORM-INSTAGRAM u2)
(define-constant PLATFORM-TIKTOK    u3)
(define-constant PLATFORM-YOUTUBE   u4)
(define-constant PLATFORM-TWITCH    u5)

;; Score bounds (0-1000, where 1000 = perfect authenticity)
(define-constant MAX-SCORE             u1000)
(define-constant MIN-ORACLE-STAKE      u1000000)   ;; 1 STX in micro-STX
(define-constant DISPUTE-STAKE         u500000)    ;; 0.5 STX in micro-STX
(define-constant ORACLE-REPORT-REWARD  u100000)    ;; 0.1 STX
(define-constant UPDATE-COOLDOWN       u144)       ;; ~1 day in blocks

;; Authenticity tier thresholds
(define-constant TIER-BRONZE   u250)
(define-constant TIER-SILVER   u500)
(define-constant TIER-GOLD     u750)
(define-constant TIER-PLATINUM u900)

;; ============================================================
;; DATA VARS
;; ============================================================

(define-data-var total-influencers  uint u0)
(define-data-var total-oracles      uint u0)
(define-data-var total-reports      uint u0)
(define-data-var total-disputes     uint u0)
(define-data-var contract-paused    bool false)
(define-data-var treasury-balance   uint u0)

;; ============================================================
;; DATA MAPS
;; ============================================================

;; Core influencer profile
(define-map influencers
  { influencer: principal }
  {
    display-name:        (string-ascii 64),
    platform:            uint,
    platform-handle:     (string-ascii 64),
    registered-at:       uint,
    total-followers:     uint,
    authentic-followers: uint,
    bot-ratio:           uint,   ;; basis points (0-10000)
    engagement-rate:     uint,   ;; basis points
    avg-likes:           uint,
    avg-comments:        uint,
    avg-shares:          uint,
    avg-views:           uint,
    total-posts:         uint,
    authenticity-score:  uint,   ;; 0-1000
    last-updated-block:  uint,
    report-count:        uint,
    dispute-count:       uint,
    is-verified:         bool,
    is-flagged:          bool,
    verified-by:         (optional principal)
  }
)

;; Oracle registry
(define-map oracles
  { oracle: principal }
  {
    name:            (string-ascii 64),
    staked-amount:   uint,
    reports-filed:   uint,
    disputes-lost:   uint,
    accuracy-score:  uint,   ;; 0-1000
    registered-at:   uint,
    is-active:       bool
  }
)

;; Individual engagement reports submitted by oracles
(define-map engagement-reports
  { report-id: uint }
  {
    influencer:          principal,
    oracle:              principal,
    platform:            uint,
    submitted-at:        uint,
    snapshot-block:      uint,
    followers:           uint,
    authentic-followers: uint,
    bot-ratio:           uint,
    engagement-rate:     uint,
    avg-likes:           uint,
    avg-comments:        uint,
    avg-shares:          uint,
    avg-views:           uint,
    total-posts:         uint,
    suggested-score:     uint,
    is-disputed:         bool,
    dispute-resolved:    bool
  }
)

;; Latest report ID per influencer (for quick lookup)
(define-map influencer-latest-report
  { influencer: principal }
  { report-id: uint }
)

;; Dispute records
(define-map disputes
  { dispute-id: uint }
  {
    report-id:      uint,
    challenger:     principal,
    staked-amount:  uint,
    reason:         (string-ascii 256),
    opened-at:      uint,
    resolved-at:    (optional uint),
    resolution:     (optional bool),   ;; true = dispute upheld, false = dismissed
    resolved-by:    (optional principal)
  }
)

;; Follower verification: tracks who verified a given influencer
(define-map follower-verifications
  { influencer: principal, follower: principal }
  {
    verified-at: uint,
    platform:    uint,
    is-organic:  bool
  }
)

;; Per-influencer on-chain follower verification count
(define-map influencer-verification-count
  { influencer: principal }
  { count: uint }
)

;; Report index per influencer: index -> report-id
(define-map influencer-report-index
  { influencer: principal, index: uint }
  { report-id: uint }
)

;; ============================================================
;; PRIVATE HELPERS
;; ============================================================

(define-private (is-owner)
  (is-eq tx-sender CONTRACT-OWNER)
)

(define-private (is-valid-platform (platform uint))
  (or
    (is-eq platform PLATFORM-TWITTER)
    (is-eq platform PLATFORM-INSTAGRAM)
    (is-eq platform PLATFORM-TIKTOK)
    (is-eq platform PLATFORM-YOUTUBE)
    (is-eq platform PLATFORM-TWITCH)
  )
)

(define-private (clamp-score (raw uint))
  (if (> raw MAX-SCORE) MAX-SCORE raw)
)

;; Weighted authenticity score calculation:
;;   40% authentic-follower ratio  (0-400 pts)
;;   30% engagement rate           (0-300 pts)
;;   20% bot-ratio penalty         (0-200 pts deducted)
;;   10% oracle accuracy bonus     (0-100 pts)
(define-private (calculate-authenticity-score
    (authentic-foll uint)
    (total-foll     uint)
    (engagement     uint)
    (bot-ratio      uint)
    (oracle-acc     uint))
  (let (
    (follower-component
      (if (> total-foll u0)
        (/ (* (* authentic-foll u400) u10) total-foll)
        u0))
    (engagement-component
      (/ (* engagement u300) u10000))
    (bot-penalty
      (/ (* bot-ratio u200) u10000))
    (accuracy-bonus
      (/ oracle-acc u10))
    (raw-positive
      (+ follower-component (+ engagement-component accuracy-bonus)))
  )
    (clamp-score
      (if (> raw-positive bot-penalty)
        (- raw-positive bot-penalty)
        u0))
  )
)

(define-private (get-next-report-id)
  (let ((next (+ (var-get total-reports) u1)))
    (var-set total-reports next)
    next
  )
)

(define-private (get-next-dispute-id)
  (let ((next (+ (var-get total-disputes) u1)))
    (var-set total-disputes next)
    next
  )
)

;; ============================================================
;; ADMIN FUNCTIONS
;; ============================================================

;; Pause or unpause the contract
(define-public (set-paused (paused bool))
  (begin
    (asserts! (is-owner) ERR-NOT-OWNER)
    (var-set contract-paused paused)
    (ok paused)
  )
)

;; Withdraw accumulated treasury fees to a recipient
(define-public (withdraw-treasury (amount uint) (recipient principal))
  (begin
    (asserts! (is-owner) ERR-NOT-OWNER)
    (asserts! (<= amount (var-get treasury-balance)) ERR-INVALID-PARAMS)
    (var-set treasury-balance (- (var-get treasury-balance) amount))
    (as-contract (stx-transfer? amount tx-sender recipient))
  )
)

;; ============================================================
;; ORACLE MANAGEMENT
;; ============================================================

;; Register as an oracle by staking the minimum STX requirement
(define-public (register-oracle (name (string-ascii 64)))
  (begin
    (asserts! (not (var-get contract-paused))                               ERR-INVALID-PARAMS)
    (asserts! (> (len name) u0)                                             ERR-INVALID-PARAMS)
    (asserts! (is-none (map-get? oracles { oracle: tx-sender }))            ERR-ALREADY-ORACLE)
    (try! (stx-transfer? MIN-ORACLE-STAKE tx-sender (as-contract tx-sender)))
    (map-set oracles
      { oracle: tx-sender }
      {
        name:            name,
        staked-amount:   MIN-ORACLE-STAKE,
        reports-filed:   u0,
        disputes-lost:   u0,
        accuracy-score:  u800,
        registered-at:   stacks-block-height,
        is-active:       true
      }
    )
    (var-set total-oracles (+ (var-get total-oracles) u1))
    (ok true)
  )
)

;; Oracle voluntarily deregisters and reclaims their stake
(define-public (deregister-oracle)
  (let (
    (oracle-data (unwrap! (map-get? oracles { oracle: tx-sender }) ERR-ORACLE-NOT-FOUND))
    (stake       (get staked-amount oracle-data))
  )
    (asserts! (get is-active oracle-data) ERR-ORACLE-NOT-FOUND)
    (map-set oracles
      { oracle: tx-sender }
      (merge oracle-data { is-active: false, staked-amount: u0 })
    )
    (as-contract (stx-transfer? stake tx-sender tx-sender))
  )
)

;; Owner slashes a misbehaving oracle's stake
(define-public (slash-oracle (oracle principal) (amount uint))
  (let (
    (oracle-data   (unwrap! (map-get? oracles { oracle: oracle }) ERR-ORACLE-NOT-FOUND))
    (current-stake (get staked-amount oracle-data))
    (slash-amount  (if (> amount current-stake) current-stake amount))
  )
    (asserts! (is-owner) ERR-NOT-OWNER)
    (map-set oracles
      { oracle: oracle }
      (merge oracle-data {
        staked-amount: (- current-stake slash-amount),
        is-active:     (> (- current-stake slash-amount) u0)
      })
    )
    (var-set treasury-balance (+ (var-get treasury-balance) slash-amount))
    (ok slash-amount)
  )
)

;; ============================================================
;; INFLUENCER REGISTRATION
;; ============================================================

(define-public (register-influencer
    (display-name    (string-ascii 64))
    (platform        uint)
    (platform-handle (string-ascii 64)))
  (begin
    (asserts! (not (var-get contract-paused))                                       ERR-INVALID-PARAMS)
    (asserts! (> (len display-name) u0)                                             ERR-INVALID-PARAMS)
    (asserts! (> (len platform-handle) u0)                                          ERR-INVALID-PARAMS)
    (asserts! (is-valid-platform platform)                                          ERR-INVALID-PLATFORM)
    (asserts! (is-none (map-get? influencers { influencer: tx-sender }))            ERR-ALREADY-REGISTERED)
    (map-set influencers
      { influencer: tx-sender }
      {
        display-name:        display-name,
        platform:            platform,
        platform-handle:     platform-handle,
        registered-at:       stacks-block-height,
        total-followers:     u0,
        authentic-followers: u0,
        bot-ratio:           u0,
        engagement-rate:     u0,
        avg-likes:           u0,
        avg-comments:        u0,
        avg-shares:          u0,
        avg-views:           u0,
        total-posts:         u0,
        authenticity-score:  u0,
        last-updated-block:  stacks-block-height,
        report-count:        u0,
        dispute-count:       u0,
        is-verified:         false,
        is-flagged:          false,
        verified-by:         none
      }
    )
    (map-set influencer-verification-count
      { influencer: tx-sender }
      { count: u0 }
    )
    (var-set total-influencers (+ (var-get total-influencers) u1))
    (ok true)
  )
)

;; Influencer updates their own display name
(define-public (update-display-name (new-name (string-ascii 64)))
  (let ((profile (unwrap! (map-get? influencers { influencer: tx-sender }) ERR-NOT-REGISTERED)))
    (asserts! (> (len new-name) u0) ERR-INVALID-PARAMS)
    (map-set influencers
      { influencer: tx-sender }
      (merge profile { display-name: new-name })
    )
    (ok true)
  )
)

;; ============================================================
;; ORACLE ENGAGEMENT REPORTS
;; ============================================================

;; Oracle submits a full engagement and authenticity snapshot for an influencer
(define-public (submit-report
    (influencer          principal)
    (platform            uint)
    (followers           uint)
    (authentic-followers uint)
    (bot-ratio           uint)
    (engagement-rate     uint)
    (avg-likes           uint)
    (avg-comments        uint)
    (avg-shares          uint)
    (avg-views           uint)
    (total-posts         uint))
  (let (
    (oracle-data (unwrap! (map-get? oracles { oracle: tx-sender }) ERR-ORACLE-NOT-FOUND))
    (inf-data    (unwrap! (map-get? influencers { influencer: influencer }) ERR-NOT-REGISTERED))
    (report-id   (get-next-report-id))
    (new-score
      (calculate-authenticity-score
        authentic-followers followers engagement-rate bot-ratio
        (get accuracy-score oracle-data)))
    (current-count (get report-count inf-data))
  )
    (asserts! (not (var-get contract-paused))    ERR-INVALID-PARAMS)
    (asserts! (get is-active oracle-data)        ERR-NOT-ORACLE)
    (asserts! (is-valid-platform platform)       ERR-INVALID-PLATFORM)
    (asserts! (<= bot-ratio u10000)              ERR-INVALID-PARAMS)
    (asserts! (<= engagement-rate u10000)        ERR-INVALID-PARAMS)
    (asserts! (<= authentic-followers followers) ERR-INVALID-PARAMS)
    (asserts!
      (>= stacks-block-height
        (+ (get last-updated-block inf-data) UPDATE-COOLDOWN))
      ERR-COOLDOWN-ACTIVE)

    ;; Persist the engagement report
    (map-set engagement-reports
      { report-id: report-id }
      {
        influencer:          influencer,
        oracle:              tx-sender,
        platform:            platform,
        submitted-at:        stacks-block-height,
        snapshot-block:      stacks-block-height,
        followers:           followers,
        authentic-followers: authentic-followers,
        bot-ratio:           bot-ratio,
        engagement-rate:     engagement-rate,
        avg-likes:           avg-likes,
        avg-comments:        avg-comments,
        avg-shares:          avg-shares,
        avg-views:           avg-views,
        total-posts:         total-posts,
        suggested-score:     new-score,
        is-disputed:         false,
        dispute-resolved:    false
      }
    )

    ;; Update latest-report pointer and indexed history
    (map-set influencer-latest-report { influencer: influencer } { report-id: report-id })
    (map-set influencer-report-index
      { influencer: influencer, index: current-count }
      { report-id: report-id }
    )

    ;; Apply new metrics to the influencer profile
    (map-set influencers
      { influencer: influencer }
      (merge inf-data {
        total-followers:     followers,
        authentic-followers: authentic-followers,
        bot-ratio:           bot-ratio,
        engagement-rate:     engagement-rate,
        avg-likes:           avg-likes,
        avg-comments:        avg-comments,
        avg-shares:          avg-shares,
        avg-views:           avg-views,
        total-posts:         total-posts,
        authenticity-score:  new-score,
        last-updated-block:  stacks-block-height,
        report-count:        (+ current-count u1)
      })
    )

    ;; Increment oracle report counter
    (map-set oracles
      { oracle: tx-sender }
      (merge oracle-data { reports-filed: (+ (get reports-filed oracle-data) u1) })
    )

    ;; Pay report reward from treasury when funds are available
    (if (>= (var-get treasury-balance) ORACLE-REPORT-REWARD)
      (begin
        (var-set treasury-balance (- (var-get treasury-balance) ORACLE-REPORT-REWARD))
        (unwrap! (as-contract (stx-transfer? ORACLE-REPORT-REWARD tx-sender tx-sender)) ERR-INVALID-PARAMS)
      )
      true
    )
    (ok report-id)
  )
)

;; ============================================================
;; FOLLOWER VERIFICATION
;; ============================================================

;; Any principal (except the influencer themselves) can
;; attest on-chain as an organic follower of an influencer
(define-public (verify-as-follower
    (influencer principal)
    (platform   uint)
    (is-organic bool))
  (let (
    (vc-data (default-to { count: u0 }
               (map-get? influencer-verification-count { influencer: influencer })))
  )
    (asserts! (not (var-get contract-paused))  ERR-INVALID-PARAMS)
    (asserts! (is-some (map-get? influencers { influencer: influencer })) ERR-NOT-REGISTERED)
    (asserts! (is-valid-platform platform)     ERR-INVALID-PLATFORM)
    (asserts! (not (is-eq tx-sender influencer)) ERR-SELF-VERIFY)
    (asserts!
      (is-none (map-get? follower-verifications
        { influencer: influencer, follower: tx-sender }))
      ERR-ALREADY-VERIFIED
    )
    (map-set follower-verifications
      { influencer: influencer, follower: tx-sender }
      {
        verified-at: stacks-block-height,
        platform:    platform,
        is-organic:  is-organic
      }
    )
    (map-set influencer-verification-count
      { influencer: influencer }
      { count: (+ (get count vc-data) u1) }
    )
    (ok true)
  )
)

;; ============================================================
;; DISPUTE SYSTEM
;; ============================================================

;; Anyone can open a dispute against a report by staking STX
(define-public (dispute-report (report-id uint) (reason (string-ascii 256)))
  (let (
    (report     (unwrap! (map-get? engagement-reports { report-id: report-id }) ERR-REPORT-NOT-FOUND))
    (inf-data   (unwrap! (map-get? influencers { influencer: (get influencer report) }) ERR-NOT-REGISTERED))
    (dispute-id (get-next-dispute-id))
  )
    (asserts! (not (var-get contract-paused)) ERR-INVALID-PARAMS)
    (asserts! (not (get is-disputed report))  ERR-ALREADY-DISPUTED)
    (asserts! (> (len reason) u0)             ERR-INVALID-PARAMS)
    (try! (stx-transfer? DISPUTE-STAKE tx-sender (as-contract tx-sender)))

    ;; Mark report as under dispute
    (map-set engagement-reports
      { report-id: report-id }
      (merge report { is-disputed: true })
    )

    ;; Increment influencer's dispute counter
    (map-set influencers
      { influencer: (get influencer report) }
      (merge inf-data { dispute-count: (+ (get dispute-count inf-data) u1) })
    )

    (map-set disputes
      { dispute-id: dispute-id }
      {
        report-id:     report-id,
        challenger:    tx-sender,
        staked-amount: DISPUTE-STAKE,
        reason:        reason,
        opened-at:     stacks-block-height,
        resolved-at:   none,
        resolution:    none,
        resolved-by:   none
      }
    )
    (ok dispute-id)
  )
)

;; Contract owner adjudicates a dispute
(define-public (resolve-dispute (dispute-id uint) (upheld bool))
  (let (
    (dispute     (unwrap! (map-get? disputes { dispute-id: dispute-id }) ERR-DISPUTE-NOT-FOUND))
    (report      (unwrap! (map-get? engagement-reports
                    { report-id: (get report-id dispute) }) ERR-REPORT-NOT-FOUND))
    (oracle-data (unwrap! (map-get? oracles { oracle: (get oracle report) }) ERR-ORACLE-NOT-FOUND))
  )
    (asserts! (is-owner) ERR-NOT-OWNER)
    (asserts! (is-none (get resolution dispute)) ERR-INVALID-PARAMS)

    ;; Mark report as resolved
    (map-set engagement-reports
      { report-id: (get report-id dispute) }
      (merge report { dispute-resolved: true })
    )

    (if upheld
      ;; Dispute upheld: penalise oracle; return challenger stake + reward
      (begin
        (map-set oracles
          { oracle: (get oracle report) }
          (merge oracle-data {
            disputes-lost:  (+ (get disputes-lost oracle-data) u1),
            accuracy-score: (if (>= (get accuracy-score oracle-data) u50)
                               (- (get accuracy-score oracle-data) u50)
                               u0)
          })
        )
        (unwrap!
          (as-contract (stx-transfer?
            (+ (get staked-amount dispute) ORACLE-REPORT-REWARD)
            tx-sender
            (get challenger dispute)))
          ERR-INVALID-PARAMS)
      )
      ;; Dispute dismissed: challenger forfeits stake; oracle accuracy improves
      (begin
        (var-set treasury-balance
          (+ (var-get treasury-balance) (get staked-amount dispute)))
        (map-set oracles
          { oracle: (get oracle report) }
          (merge oracle-data {
            accuracy-score: (clamp-score (+ (get accuracy-score oracle-data) u10))
          })
        )
        true
      )
    )

    ;; Finalise the dispute record
    (map-set disputes
      { dispute-id: dispute-id }
      (merge dispute {
        resolved-at: (some stacks-block-height),
        resolution:  (some upheld),
        resolved-by: (some tx-sender)
      })
    )
    (ok true)
  )
)

;; ============================================================
;; VERIFICATION BADGES (OWNER-ISSUED)
;; ============================================================

;; Owner grants a blue-tick verified badge to a legitimate influencer
(define-public (grant-verification (influencer principal))
  (let ((inf-data (unwrap! (map-get? influencers { influencer: influencer }) ERR-NOT-REGISTERED)))
    (asserts! (is-owner)                        ERR-NOT-OWNER)
    (asserts! (not (get is-verified inf-data))  ERR-ALREADY-VERIFIED)
    (map-set influencers
      { influencer: influencer }
      (merge inf-data { is-verified: true, verified-by: (some tx-sender) })
    )
    (ok true)
  )
)

;; Owner revokes a verified badge
(define-public (revoke-verification (influencer principal))
  (let ((inf-data (unwrap! (map-get? influencers { influencer: influencer }) ERR-NOT-REGISTERED)))
    (asserts! (is-owner)               ERR-NOT-OWNER)
    (asserts! (get is-verified inf-data) ERR-NOT-VERIFIED)
    (map-set influencers
      { influencer: influencer }
      (merge inf-data { is-verified: false, verified-by: none })
    )
    (ok true)
  )
)

;; Owner flags or unflags a suspicious influencer
(define-public (flag-influencer (influencer principal) (flagged bool))
  (let ((inf-data (unwrap! (map-get? influencers { influencer: influencer }) ERR-NOT-REGISTERED)))
    (asserts! (is-owner) ERR-NOT-OWNER)
    (map-set influencers
      { influencer: influencer }
      (merge inf-data { is-flagged: flagged })
    )
    (ok true)
  )
)

;; ============================================================
;; READ-ONLY: INFLUENCER QUERIES
;; ============================================================

(define-read-only (get-influencer (influencer principal))
  (map-get? influencers { influencer: influencer })
)

(define-read-only (get-influencer-score (influencer principal))
  (match (map-get? influencers { influencer: influencer })
    inf-data (ok (get authenticity-score inf-data))
    ERR-NOT-REGISTERED
  )
)

;; Returns the tier label based on the current authenticity score
(define-read-only (get-influencer-tier (influencer principal))
  (match (map-get? influencers { influencer: influencer })
    inf-data
      (let ((score (get authenticity-score inf-data)))
        (ok
          (if (>= score TIER-PLATINUM) "PLATINUM"
            (if (>= score TIER-GOLD)     "GOLD"
              (if (>= score TIER-SILVER)   "SILVER"
                (if (>= score TIER-BRONZE)   "BRONZE"
                  "UNRANKED"))))))
    ERR-NOT-REGISTERED
  )
)

(define-read-only (get-follower-stats (influencer principal))
  (match (map-get? influencers { influencer: influencer })
    inf-data
      (ok {
        total-followers:    (get total-followers inf-data),
        authentic-followers:(get authentic-followers inf-data),
        bot-ratio:          (get bot-ratio inf-data),
        on-chain-verifications:
          (match (map-get? influencer-verification-count { influencer: influencer })
            vc (get count vc)
            u0)
      })
    ERR-NOT-REGISTERED
  )
)

(define-read-only (get-engagement-metrics (influencer principal))
  (match (map-get? influencers { influencer: influencer })
    inf-data
      (ok {
        engagement-rate: (get engagement-rate inf-data),
        avg-likes:       (get avg-likes inf-data),
        avg-comments:    (get avg-comments inf-data),
        avg-shares:      (get avg-shares inf-data),
        avg-views:       (get avg-views inf-data),
        total-posts:     (get total-posts inf-data)
      })
    ERR-NOT-REGISTERED
  )
)

(define-read-only (is-follower-verified (influencer principal) (follower principal))
  (is-some (map-get? follower-verifications { influencer: influencer, follower: follower }))
)

(define-read-only (get-follower-verification (influencer principal) (follower principal))
  (map-get? follower-verifications { influencer: influencer, follower: follower })
)

;; ============================================================
;; READ-ONLY: REPORT QUERIES
;; ============================================================

(define-read-only (get-report (report-id uint))
  (map-get? engagement-reports { report-id: report-id })
)

(define-read-only (get-latest-report (influencer principal))
  (match (map-get? influencer-latest-report { influencer: influencer })
    ptr (map-get? engagement-reports { report-id: (get report-id ptr) })
    none
  )
)

(define-read-only (get-report-by-index (influencer principal) (index uint))
  (match (map-get? influencer-report-index { influencer: influencer, index: index })
    ptr (map-get? engagement-reports { report-id: (get report-id ptr) })
    none
  )
)

;; ============================================================
;; READ-ONLY: ORACLE QUERIES
;; ============================================================

(define-read-only (get-oracle (oracle principal))
  (map-get? oracles { oracle: oracle })
)

(define-read-only (is-active-oracle (oracle principal))
  (match (map-get? oracles { oracle: oracle })
    entry (get is-active entry)
    false
  )
)

;; ============================================================
;; READ-ONLY: DISPUTE QUERIES
;; ============================================================

(define-read-only (get-dispute (dispute-id uint))
  (map-get? disputes { dispute-id: dispute-id })
)

;; ============================================================
;; READ-ONLY: CONTRACT STATS
;; ============================================================

(define-read-only (get-contract-stats)
  {
    total-influencers: (var-get total-influencers),
    total-oracles:     (var-get total-oracles),
    total-reports:     (var-get total-reports),
    total-disputes:    (var-get total-disputes),
    treasury-balance:  (var-get treasury-balance),
    is-paused:         (var-get contract-paused)
  }
)

(define-read-only (get-platform-name (platform uint))
  (if (is-eq platform PLATFORM-TWITTER)    "Twitter"
    (if (is-eq platform PLATFORM-INSTAGRAM) "Instagram"
      (if (is-eq platform PLATFORM-TIKTOK)    "TikTok"
        (if (is-eq platform PLATFORM-YOUTUBE)   "YouTube"
          (if (is-eq platform PLATFORM-TWITCH)    "Twitch"
            "Unknown")))))
)
