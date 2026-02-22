;; title: ContractorChain
;; version: 1.0.0
;; summary: Service provider selection governance with rating oracles and performance-based contractor reputation mechanics
;; description: A decentralized platform for contractor registration, job posting, proposal submission,
;;              oracle-based performance rating, and reputation-driven contractor selection governance.

;; ============================================================
;; CONSTANTS
;; ============================================================

(define-constant CONTRACT-OWNER tx-sender)

;; --- Error Codes ---
(define-constant ERR-NOT-AUTHORIZED          (err u100))
(define-constant ERR-ALREADY-REGISTERED      (err u101))
(define-constant ERR-NOT-REGISTERED          (err u102))
(define-constant ERR-ORACLE-EXISTS           (err u103))
(define-constant ERR-NOT-AN-ORACLE           (err u104))
(define-constant ERR-JOB-NOT-FOUND           (err u105))
(define-constant ERR-JOB-NOT-OPEN            (err u106))
(define-constant ERR-PROPOSAL-NOT-FOUND      (err u107))
(define-constant ERR-ALREADY-PROPOSED        (err u108))
(define-constant ERR-CONTRACTOR-SUSPENDED    (err u109))
(define-constant ERR-CONTRACTOR-INELIGIBLE   (err u110))
(define-constant ERR-JOB-NOT-IN-PROGRESS     (err u111))
(define-constant ERR-INVALID-RATING          (err u112))
(define-constant ERR-RATING-EXISTS           (err u113))
(define-constant ERR-INVALID-INPUT           (err u114))
(define-constant ERR-INSUFFICIENT-BUDGET     (err u115))
(define-constant ERR-NOT-JOB-CLIENT          (err u116))
(define-constant ERR-PROPOSAL-NOT-PENDING    (err u117))
(define-constant ERR-ORACLE-INACTIVE         (err u118))

;; --- Reputation Thresholds ---
;; Reputation scores are in range 1-100
(define-constant MIN-REPUTATION-FOR-SELECTION u50) ;; minimum avg score to be selectable
(define-constant MIN-RATINGS-FOR-SELECTION    u3)  ;; must have at least 3 oracle ratings
(define-constant MAX-RATING-SCORE             u100)
(define-constant MIN-RATING-SCORE             u1)

;; --- Job Status Codes ---
(define-constant JOB-STATUS-OPEN        u1)
(define-constant JOB-STATUS-IN-PROGRESS u2)
(define-constant JOB-STATUS-COMPLETED   u3)
(define-constant JOB-STATUS-CANCELLED   u4)

;; --- Proposal Status Codes ---
(define-constant PROPOSAL-STATUS-PENDING  u1)
(define-constant PROPOSAL-STATUS-ACCEPTED u2)
(define-constant PROPOSAL-STATUS-REJECTED u3)

;; ============================================================
;; DATA VARIABLES
;; ============================================================

(define-data-var next-job-id      uint u1)
(define-data-var next-proposal-id uint u1)
(define-data-var next-rating-id   uint u1)
(define-data-var total-contractors uint u0)
(define-data-var total-jobs        uint u0)
(define-data-var total-oracles     uint u0)
(define-data-var total-ratings     uint u0)

;; ============================================================
;; DATA MAPS
;; ============================================================

;; Registered contractor profiles
(define-map contractors
  principal
  {
    name:             (string-ascii 64),
    specialty:        (string-ascii 128),
    rating-total:     uint,   ;; cumulative sum of all rating scores received
    rating-count:     uint,   ;; number of oracle ratings received
    jobs-completed:   uint,
    jobs-in-progress: uint,
    active:           bool,
    suspended:        bool,
    registered-at:    uint    ;; stacks-block-height at registration
  }
)

;; Trusted rating oracle registry
(define-map oracles
  principal
  {
    name:              (string-ascii 64),
    active:            bool,
    ratings-submitted: uint,
    added-at:          uint
  }
)

;; Job / project listings posted by clients
(define-map jobs
  uint  ;; job-id
  {
    client:                principal,
    title:                 (string-ascii 128),
    description:           (string-ascii 256),
    budget:                uint,   ;; in microSTX
    required-reputation:   uint,   ;; minimum avg reputation score required (0 = open to all)
    status:                uint,   ;; JOB-STATUS-*
    selected-contractor:   (optional principal),
    created-at:            uint,
    completed-at:          (optional uint)
  }
)

;; Contractor proposals submitted for jobs
(define-map proposals
  uint  ;; proposal-id
  {
    job-id:       uint,
    contractor:   principal,
    bid-amount:   uint,   ;; in microSTX
    cover-letter: (string-ascii 256),
    status:       uint,   ;; PROPOSAL-STATUS-*
    submitted-at: uint
  }
)

;; Prevent duplicate proposals: contractor -> job -> proposal-id
(define-map contractor-job-proposal
  { contractor: principal, job-id: uint }
  uint  ;; proposal-id
)

;; Oracle performance ratings for completed jobs
(define-map ratings
  uint  ;; rating-id
  {
    job-id:       uint,
    contractor:   principal,
    oracle:       principal,
    score:        uint,   ;; 1-100
    feedback:     (string-ascii 256),
    submitted-at: uint
  }
)

;; Prevent duplicate oracle ratings per job: (job-id, oracle) -> rating-id
(define-map job-oracle-rating
  { job-id: uint, oracle: principal }
  uint  ;; rating-id
)

;; ============================================================
;; PRIVATE HELPER FUNCTIONS
;; ============================================================

;; Check whether the transaction sender is the contract owner
(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT-OWNER)
)

;; Compute average reputation score (0 if no ratings yet)
(define-private (compute-reputation (rating-total uint) (rating-count uint))
  (if (is-eq rating-count u0)
    u0
    (/ rating-total rating-count)
  )
)

;; Determine whether a contractor is eligible to receive job selections.
;; New contractors (0 ratings) are bootstrapped as eligible; once they
;; accumulate MIN-RATINGS-FOR-SELECTION ratings, they must maintain
;; MIN-REPUTATION-FOR-SELECTION average score.
(define-private (is-eligible-contractor (contractor-principal principal))
  (match (map-get? contractors contractor-principal)
    contractor-data
      (let (
        (rating-count (get rating-count contractor-data))
        (reputation   (compute-reputation
                         (get rating-total contractor-data)
                         rating-count))
      )
        (and
          (get active contractor-data)
          (not (get suspended contractor-data))
          (or
            (< rating-count MIN-RATINGS-FOR-SELECTION) ;; not enough data yet -> allowed
            (>= reputation MIN-REPUTATION-FOR-SELECTION)
          )
        )
      )
    false
  )
)

;; ============================================================
;; PUBLIC FUNCTIONS - CONTRACTOR MANAGEMENT
;; ============================================================

;; Register a new contractor profile
(define-public (register-contractor
    (name      (string-ascii 64))
    (specialty (string-ascii 128)))
  (begin
    (asserts! (> (len name) u0)                                   ERR-INVALID-INPUT)
    (asserts! (is-none (map-get? contractors tx-sender))          ERR-ALREADY-REGISTERED)
    (map-set contractors tx-sender {
      name:             name,
      specialty:        specialty,
      rating-total:     u0,
      rating-count:     u0,
      jobs-completed:   u0,
      jobs-in-progress: u0,
      active:           true,
      suspended:        false,
      registered-at:    stacks-block-height
    })
    (var-set total-contractors (+ (var-get total-contractors) u1))
    (ok true)
  )
)

;; Update own contractor profile (name / specialty)
(define-public (update-contractor-profile
    (name      (string-ascii 64))
    (specialty (string-ascii 128)))
  (let ((contractor-data (unwrap! (map-get? contractors tx-sender) ERR-NOT-REGISTERED)))
    (asserts! (> (len name) u0)              ERR-INVALID-INPUT)
    (asserts! (not (get suspended contractor-data)) ERR-CONTRACTOR-SUSPENDED)
    (map-set contractors tx-sender
      (merge contractor-data { name: name, specialty: specialty }))
    (ok true)
  )
)

;; Temporarily deactivate own contractor listing
(define-public (deactivate-contractor)
  (let ((contractor-data (unwrap! (map-get? contractors tx-sender) ERR-NOT-REGISTERED)))
    (map-set contractors tx-sender
      (merge contractor-data { active: false }))
    (ok true)
  )
)

;; Re-activate own contractor listing
(define-public (reactivate-contractor)
  (let ((contractor-data (unwrap! (map-get? contractors tx-sender) ERR-NOT-REGISTERED)))
    (asserts! (not (get suspended contractor-data)) ERR-CONTRACTOR-SUSPENDED)
    (map-set contractors tx-sender
      (merge contractor-data { active: true }))
    (ok true)
  )
)

;; ============================================================
;; PUBLIC FUNCTIONS - ORACLE MANAGEMENT (owner only)
;; ============================================================

;; Register a new trusted rating oracle
(define-public (add-oracle
    (oracle-address principal)
    (oracle-name    (string-ascii 64)))
  (begin
    (asserts! (is-contract-owner)                             ERR-NOT-AUTHORIZED)
    (asserts! (> (len oracle-name) u0)                        ERR-INVALID-INPUT)
    (asserts! (is-none (map-get? oracles oracle-address))     ERR-ORACLE-EXISTS)
    (map-set oracles oracle-address {
      name:              oracle-name,
      active:            true,
      ratings-submitted: u0,
      added-at:          stacks-block-height
    })
    (var-set total-oracles (+ (var-get total-oracles) u1))
    (ok true)
  )
)

;; Deactivate an oracle (stops it from submitting new ratings)
(define-public (deactivate-oracle (oracle-address principal))
  (let ((oracle-data (unwrap! (map-get? oracles oracle-address) ERR-NOT-AN-ORACLE)))
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (map-set oracles oracle-address (merge oracle-data { active: false }))
    (ok true)
  )
)

;; Reactivate a previously deactivated oracle
(define-public (reactivate-oracle (oracle-address principal))
  (let ((oracle-data (unwrap! (map-get? oracles oracle-address) ERR-NOT-AN-ORACLE)))
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (map-set oracles oracle-address (merge oracle-data { active: true }))
    (ok true)
  )
)

;; ============================================================
;; PUBLIC FUNCTIONS - GOVERNANCE (owner only)
;; ============================================================

;; Suspend a contractor for policy violations (disables selection & proposals)
(define-public (suspend-contractor (contractor-address principal))
  (let ((contractor-data (unwrap! (map-get? contractors contractor-address) ERR-NOT-REGISTERED)))
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (map-set contractors contractor-address
      (merge contractor-data { suspended: true, active: false }))
    (ok true)
  )
)

;; Reinstate a suspended contractor
(define-public (reinstate-contractor (contractor-address principal))
  (let ((contractor-data (unwrap! (map-get? contractors contractor-address) ERR-NOT-REGISTERED)))
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (map-set contractors contractor-address
      (merge contractor-data { suspended: false, active: true }))
    (ok true)
  )
)

;; ============================================================
;; PUBLIC FUNCTIONS - JOB MANAGEMENT
;; ============================================================

;; Post a new job listing
(define-public (post-job
    (title               (string-ascii 128))
    (description         (string-ascii 256))
    (budget              uint)
    (required-reputation uint))
  (let ((job-id (var-get next-job-id)))
    (asserts! (> (len title) u0)                      ERR-INVALID-INPUT)
    (asserts! (> (len description) u0)                ERR-INVALID-INPUT)
    (asserts! (> budget u0)                           ERR-INSUFFICIENT-BUDGET)
    (asserts! (<= required-reputation MAX-RATING-SCORE) ERR-INVALID-INPUT)
    (map-set jobs job-id {
      client:              tx-sender,
      title:               title,
      description:         description,
      budget:              budget,
      required-reputation: required-reputation,
      status:              JOB-STATUS-OPEN,
      selected-contractor: none,
      created-at:          stacks-block-height,
      completed-at:        none
    })
    (var-set next-job-id (+ job-id u1))
    (var-set total-jobs  (+ (var-get total-jobs) u1))
    (ok job-id)
  )
)

;; Cancel an open job (client only)
(define-public (cancel-job (job-id uint))
  (let ((job-data (unwrap! (map-get? jobs job-id) ERR-JOB-NOT-FOUND)))
    (asserts! (is-eq (get client job-data) tx-sender)      ERR-NOT-JOB-CLIENT)
    (asserts! (is-eq (get status job-data) JOB-STATUS-OPEN) ERR-JOB-NOT-OPEN)
    (map-set jobs job-id (merge job-data { status: JOB-STATUS-CANCELLED }))
    (ok true)
  )
)

;; ============================================================
;; PUBLIC FUNCTIONS - PROPOSAL MANAGEMENT
;; ============================================================

;; Submit a proposal for an open job (contractor only)
(define-public (submit-proposal
    (job-id       uint)
    (bid-amount   uint)
    (cover-letter (string-ascii 256)))
  (let (
    (job-data        (unwrap! (map-get? jobs job-id)          ERR-JOB-NOT-FOUND))
    (contractor-data (unwrap! (map-get? contractors tx-sender) ERR-NOT-REGISTERED))
    (proposal-id     (var-get next-proposal-id))
    (reputation      (compute-reputation
                        (get rating-total contractor-data)
                        (get rating-count contractor-data)))
  )
    (asserts! (is-eq (get status job-data) JOB-STATUS-OPEN)        ERR-JOB-NOT-OPEN)
    (asserts! (get active contractor-data)                         ERR-NOT-REGISTERED)
    (asserts! (not (get suspended contractor-data))                ERR-CONTRACTOR-SUSPENDED)
    (asserts! (> (len cover-letter) u0)                            ERR-INVALID-INPUT)
    (asserts! (> bid-amount u0)                                    ERR-INVALID-INPUT)
    ;; Contractor must meet the job's required reputation threshold.
    ;; New contractors (0 ratings) are exempt from the check.
    (asserts!
      (or
        (is-eq (get rating-count contractor-data) u0)
        (>= reputation (get required-reputation job-data))
      )
      ERR-CONTRACTOR-INELIGIBLE
    )
    ;; One proposal per contractor per job
    (asserts!
      (is-none (map-get? contractor-job-proposal
                  { contractor: tx-sender, job-id: job-id }))
      ERR-ALREADY-PROPOSED
    )
    (map-set proposals proposal-id {
      job-id:       job-id,
      contractor:   tx-sender,
      bid-amount:   bid-amount,
      cover-letter: cover-letter,
      status:       PROPOSAL-STATUS-PENDING,
      submitted-at: stacks-block-height
    })
    (map-set contractor-job-proposal
      { contractor: tx-sender, job-id: job-id }
      proposal-id)
    (var-set next-proposal-id (+ proposal-id u1))
    (ok proposal-id)
  )
)

;; Accept a proposal and move the job to in-progress (client only)
(define-public (select-contractor (job-id uint) (proposal-id uint))
  (let (
    (job-data      (unwrap! (map-get? jobs job-id)           ERR-JOB-NOT-FOUND))
    (proposal-data (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
    (contractor-address (get contractor proposal-data))
    (contractor-data (unwrap!
                       (map-get? contractors contractor-address)
                       ERR-NOT-REGISTERED))
  )
    (asserts! (is-eq (get client job-data) tx-sender)                  ERR-NOT-JOB-CLIENT)
    (asserts! (is-eq (get status job-data) JOB-STATUS-OPEN)            ERR-JOB-NOT-OPEN)
    (asserts! (is-eq (get job-id proposal-data) job-id)                ERR-PROPOSAL-NOT-FOUND)
    (asserts! (is-eq (get status proposal-data) PROPOSAL-STATUS-PENDING) ERR-PROPOSAL-NOT-PENDING)
    (asserts! (get active contractor-data)                             ERR-NOT-REGISTERED)
    (asserts! (not (get suspended contractor-data))                    ERR-CONTRACTOR-SUSPENDED)
    ;; Update job -> in-progress with selected contractor
    (map-set jobs job-id (merge job-data {
      status:              JOB-STATUS-IN-PROGRESS,
      selected-contractor: (some contractor-address)
    }))
    ;; Mark proposal as accepted
    (map-set proposals proposal-id
      (merge proposal-data { status: PROPOSAL-STATUS-ACCEPTED }))
    ;; Increment contractor's in-progress counter
    (map-set contractors contractor-address
      (merge contractor-data {
        jobs-in-progress: (+ (get jobs-in-progress contractor-data) u1)
      }))
    (ok true)
  )
)

;; Mark an in-progress job as completed (client only)
(define-public (complete-job (job-id uint))
  (let (
    (job-data           (unwrap! (map-get? jobs job-id) ERR-JOB-NOT-FOUND))
    (contractor-address (unwrap! (get selected-contractor job-data) ERR-JOB-NOT-IN-PROGRESS))
    (contractor-data    (unwrap! (map-get? contractors contractor-address) ERR-NOT-REGISTERED))
  )
    (asserts! (is-eq (get client job-data) tx-sender)               ERR-NOT-JOB-CLIENT)
    (asserts! (is-eq (get status job-data) JOB-STATUS-IN-PROGRESS)  ERR-JOB-NOT-IN-PROGRESS)
    (map-set jobs job-id (merge job-data {
      status:       JOB-STATUS-COMPLETED,
      completed-at: (some stacks-block-height)
    }))
    ;; Update contractor job counters
    (map-set contractors contractor-address (merge contractor-data {
      jobs-completed:   (+ (get jobs-completed contractor-data) u1),
      jobs-in-progress: (if (> (get jobs-in-progress contractor-data) u0)
                          (- (get jobs-in-progress contractor-data) u1)
                          u0)
    }))
    (ok true)
  )
)

;; ============================================================
;; PUBLIC FUNCTIONS - ORACLE RATING SYSTEM
;; ============================================================

;; Submit a performance rating for a completed job's contractor (oracle only).
;; Each oracle may rate a given job only once. Score must be 1-100.
(define-public (submit-rating
    (job-id   uint)
    (score    uint)
    (feedback (string-ascii 256)))
  (let (
    (oracle-data        (unwrap! (map-get? oracles tx-sender) ERR-NOT-AN-ORACLE))
    (job-data           (unwrap! (map-get? jobs job-id)       ERR-JOB-NOT-FOUND))
    (contractor-address (unwrap! (get selected-contractor job-data) ERR-JOB-NOT-IN-PROGRESS))
    (contractor-data    (unwrap! (map-get? contractors contractor-address) ERR-NOT-REGISTERED))
    (rating-id          (var-get next-rating-id))
  )
    (asserts! (get active oracle-data)                                          ERR-ORACLE-INACTIVE)
    (asserts! (is-eq (get status job-data) JOB-STATUS-COMPLETED)                ERR-JOB-NOT-IN-PROGRESS)
    (asserts! (>= score MIN-RATING-SCORE)                                       ERR-INVALID-RATING)
    (asserts! (<= score MAX-RATING-SCORE)                                       ERR-INVALID-RATING)
    (asserts! (> (len feedback) u0)                                             ERR-INVALID-INPUT)
    ;; Enforce one rating per oracle per job
    (asserts!
      (is-none (map-get? job-oracle-rating { job-id: job-id, oracle: tx-sender }))
      ERR-RATING-EXISTS
    )
    ;; Persist the rating record
    (map-set ratings rating-id {
      job-id:       job-id,
      contractor:   contractor-address,
      oracle:       tx-sender,
      score:        score,
      feedback:     feedback,
      submitted-at: stacks-block-height
    })
    (map-set job-oracle-rating { job-id: job-id, oracle: tx-sender } rating-id)
    ;; Update oracle's submission counter
    (map-set oracles tx-sender
      (merge oracle-data {
        ratings-submitted: (+ (get ratings-submitted oracle-data) u1)
      }))
    ;; Accumulate score into contractor's reputation totals
    (map-set contractors contractor-address (merge contractor-data {
      rating-total: (+ (get rating-total contractor-data) score),
      rating-count: (+ (get rating-count contractor-data) u1)
    }))
    (var-set next-rating-id (+ rating-id u1))
    (var-set total-ratings  (+ (var-get total-ratings) u1))
    (ok rating-id)
  )
)

;; ============================================================
;; READ-ONLY FUNCTIONS
;; ============================================================

;; Get full contractor profile with computed reputation score
(define-read-only (get-contractor (contractor-address principal))
  (match (map-get? contractors contractor-address)
    contractor-data
      (some {
        name:             (get name contractor-data),
        specialty:        (get specialty contractor-data),
        reputation:       (compute-reputation
                            (get rating-total contractor-data)
                            (get rating-count contractor-data)),
        rating-count:     (get rating-count contractor-data),
        jobs-completed:   (get jobs-completed contractor-data),
        jobs-in-progress: (get jobs-in-progress contractor-data),
        active:           (get active contractor-data),
        suspended:        (get suspended contractor-data),
        registered-at:    (get registered-at contractor-data)
      })
    none
  )
)

;; Return only the computed reputation score for a contractor
(define-read-only (get-contractor-reputation (contractor-address principal))
  (match (map-get? contractors contractor-address)
    contractor-data
      (ok (compute-reputation
             (get rating-total contractor-data)
             (get rating-count contractor-data)))
    ERR-NOT-REGISTERED
  )
)

;; Check whether a contractor meets the platform's selection eligibility rules
(define-read-only (check-contractor-eligibility (contractor-address principal))
  (match (map-get? contractors contractor-address)
    contractor-data (ok (is-eligible-contractor contractor-address))
    ERR-NOT-REGISTERED
  )
)

;; Retrieve job listing details
(define-read-only (get-job (job-id uint))
  (map-get? jobs job-id)
)

;; Retrieve proposal details
(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals proposal-id)
)

;; Get a contractor's proposal for a specific job (if any)
(define-read-only (get-contractor-proposal
    (contractor-address principal)
    (job-id             uint))
  (match (map-get? contractor-job-proposal
            { contractor: contractor-address, job-id: job-id })
    proposal-id (map-get? proposals proposal-id)
    none
  )
)

;; Retrieve oracle details
(define-read-only (get-oracle (oracle-address principal))
  (map-get? oracles oracle-address)
)

;; Return true if the given address is a currently active oracle
(define-read-only (is-active-oracle-address (address principal))
  (match (map-get? oracles address)
    oracle-data (get active oracle-data)
    false
  )
)

;; Retrieve a specific rating record
(define-read-only (get-rating (rating-id uint))
  (map-get? ratings rating-id)
)

;; Look up whether an oracle has already rated a specific job
(define-read-only (get-job-oracle-rating
    (job-id         uint)
    (oracle-address principal))
  (map-get? job-oracle-rating { job-id: job-id, oracle: oracle-address })
)

;; Return aggregate platform statistics
(define-read-only (get-platform-stats)
  {
    total-contractors: (var-get total-contractors),
    total-jobs:        (var-get total-jobs),
    total-oracles:     (var-get total-oracles),
    total-ratings:     (var-get total-ratings),
    next-job-id:       (var-get next-job-id),
    next-proposal-id:  (var-get next-proposal-id),
    next-rating-id:    (var-get next-rating-id)
  }
)

;; Return the contract owner principal
(define-read-only (get-contract-owner)
  CONTRACT-OWNER
)

;; Return the platform's reputation eligibility thresholds
(define-read-only (get-reputation-thresholds)
  {
    min-reputation-for-selection: MIN-REPUTATION-FOR-SELECTION,
    min-ratings-for-selection:    MIN-RATINGS-FOR-SELECTION,
    max-rating-score:             MAX-RATING-SCORE,
    min-rating-score:             MIN-RATING-SCORE
  }
)
