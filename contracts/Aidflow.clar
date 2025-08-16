(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-registered (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-not-eligible (err u104))
(define-constant err-already-claimed (err u105))

(define-data-var total-grants uint u0)
(define-data-var total-beneficiaries uint u0)
(define-data-var min-eligibility-score uint u50)

(define-map grants 
    uint 
    {
        name: (string-ascii 50),
        amount: uint,
        active: bool,
        start-height: uint,
        end-height: uint,
        total-disbursed: uint
    }
)

(define-map beneficiaries 
    principal 
    {
        eligibility-score: uint,
        registered-at: uint,
        grants-received: uint,
        last-claim-height: uint
    }
)

(define-map grant-claims 
    {grant-id: uint, beneficiary: principal} 
    {claimed: bool}
)

(define-public (register-beneficiary (eligibility-score uint))
    (let
        ((beneficiary tx-sender))
        (asserts! (is-none (map-get? beneficiaries beneficiary)) err-already-registered)
        (asserts! (>= eligibility-score (var-get min-eligibility-score)) err-not-eligible)
        (map-set beneficiaries 
            beneficiary
            {
                eligibility-score: eligibility-score,
                registered-at: stacks-block-height,
                grants-received: u0,
                last-claim-height: u0
            }
        )
        (var-set total-beneficiaries (+ (var-get total-beneficiaries) u1))
        (ok true)
    )
)

(define-public (create-grant (name (string-ascii 50)) (amount uint) (duration uint))
    (let
        ((grant-id (+ (var-get total-grants) u1)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (> amount u0) err-invalid-amount)
        (map-set grants
            grant-id
            {
                name: name,
                amount: amount,
                active: true,
                start-height: stacks-block-height,
                end-height: (+ stacks-block-height duration),
                total-disbursed: u0
            }
        )
        (var-set total-grants grant-id)
        (ok grant-id)
    )
)

(define-public (deactivate-grant (grant-id uint))
    (let
        ((grant (unwrap! (map-get? grants grant-id) err-not-found)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set grants
            grant-id
            (merge grant {active: false})
        )
        (ok true)
    )
)

(define-public (claim-grant (grant-id uint))
    (let
        ((beneficiary tx-sender)
         (grant (unwrap! (map-get? grants grant-id) err-not-found))
         (beneficiary-data (unwrap! (map-get? beneficiaries beneficiary) err-not-eligible)))
        (asserts! (get active grant) err-not-eligible)
        (asserts! (is-none (map-get? grant-claims {grant-id: grant-id, beneficiary: beneficiary})) err-already-claimed)
        (asserts! (<= stacks-block-height (get end-height grant)) err-not-eligible)
        (try! (stx-transfer? (get amount grant) contract-owner beneficiary))
        (map-set grant-claims
            {grant-id: grant-id, beneficiary: beneficiary}
            {claimed: true}
        )
        (map-set grants
            grant-id
            (merge grant {total-disbursed: (+ (get total-disbursed grant) (get amount grant))})
        )
        (map-set beneficiaries
            beneficiary
            (merge beneficiary-data 
                {
                    grants-received: (+ (get grants-received beneficiary-data) u1),
                    last-claim-height: stacks-block-height
                }
            )
        )
        (ok true)
    )
)

(define-read-only (get-grant (grant-id uint))
    (ok (map-get? grants grant-id))
)

(define-read-only (get-beneficiary (address principal))
    (ok (map-get? beneficiaries address))
)

(define-read-only (get-total-grants)
    (ok (var-get total-grants))
)

(define-read-only (get-total-beneficiaries)
    (ok (var-get total-beneficiaries))
)

(define-read-only (check-grant-eligibility (grant-id uint) (beneficiary principal))
    (let
        ((grant (unwrap! (map-get? grants grant-id) err-not-found))
         (beneficiary-data (unwrap! (map-get? beneficiaries beneficiary) err-not-eligible)))
        (ok (and
            (get active grant)
            (>= (get eligibility-score beneficiary-data) (var-get min-eligibility-score))
            (is-none (map-get? grant-claims {grant-id: grant-id, beneficiary: beneficiary}))
            (<= stacks-block-height (get end-height grant))
        ))
    )
)

(define-constant err-invalid-rating (err u106))
(define-constant err-no-performance-data (err u107))
(define-constant err-rating-period-expired (err u108))
(define-constant err-already-rated (err u109))

(define-data-var total-performance-reports uint u0)
(define-data-var reputation-decay-rate uint u5)
(define-data-var performance-weight uint u30)
(define-data-var rating-window uint u2016)

(define-map grant-performance
    uint
    {
        success-rate: uint,
        total-beneficiaries: uint,
        average-rating: uint,
        total-ratings: uint,
        performance-score: uint,
        last-updated: uint
    }
)

(define-map beneficiary-reputation
    principal
    {
        reputation-score: uint,
        performance-history: uint,
        total-grants-completed: uint,
        average-performance: uint,
        last-performance-update: uint,
        reputation-tier: uint
    }
)

(define-map performance-reports
    {grant-id: uint, beneficiary: principal}
    {
        completion-status: uint,
        performance-rating: uint,
        impact-score: uint,
        reported-at: uint,
        verified: bool
    }
)

(define-map grant-ratings
    {grant-id: uint, rater: principal}
    {
        effectiveness-rating: uint,
        distribution-rating: uint,
        impact-rating: uint,
        rated-at: uint
    }
)

(define-map reputation-analytics
    principal
    {
        grant-count: uint,
        success-count: uint,
        total-impact: uint,
        reputation-trend: uint,
        risk-score: uint,
        last-calculated: uint
    }
)

(define-public (submit-performance-report 
    (grant-id uint) 
    (beneficiary principal) 
    (completion-status uint) 
    (performance-rating uint) 
    (impact-score uint))
    (let
        ((grant (unwrap! (map-get? grants grant-id) err-not-found))
         (claim-exists (is-some (map-get? grant-claims {grant-id: grant-id, beneficiary: beneficiary}))))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! claim-exists err-not-eligible)
        (asserts! (and (<= completion-status u100) (<= performance-rating u100) (<= impact-score u100)) err-invalid-rating)
        (asserts! (> stacks-block-height (get end-height grant)) err-rating-period-expired)
        (map-set performance-reports
            {grant-id: grant-id, beneficiary: beneficiary}
            {
                completion-status: completion-status,
                performance-rating: performance-rating,
                impact-score: impact-score,
                reported-at: stacks-block-height,
                verified: true
            }
        )
        (var-set total-performance-reports (+ (var-get total-performance-reports) u1))
        (unwrap-panic (update-beneficiary-reputation beneficiary grant-id completion-status performance-rating impact-score))
        (unwrap-panic (update-grant-performance grant-id))
        (ok true)
    )
)

(define-public (rate-grant-effectiveness 
    (grant-id uint) 
    (effectiveness-rating uint) 
    (distribution-rating uint) 
    (impact-rating uint))
    (let
        ((grant (unwrap! (map-get? grants grant-id) err-not-found))
         (beneficiary-data (unwrap! (map-get? beneficiaries tx-sender) err-not-eligible))
         (claim-exists (is-some (map-get? grant-claims {grant-id: grant-id, beneficiary: tx-sender}))))
        (asserts! claim-exists err-not-eligible)
        (asserts! (is-none (map-get? grant-ratings {grant-id: grant-id, rater: tx-sender})) err-already-rated)
        (asserts! (and (<= effectiveness-rating u100) (<= distribution-rating u100) (<= impact-rating u100)) err-invalid-rating)
        (asserts! (<= (- stacks-block-height (get end-height grant)) (var-get rating-window)) err-rating-period-expired)
        (map-set grant-ratings
            {grant-id: grant-id, rater: tx-sender}
            {
                effectiveness-rating: effectiveness-rating,
                distribution-rating: distribution-rating,
                impact-rating: impact-rating,
                rated-at: stacks-block-height
            }
        )
        (unwrap-panic (update-grant-performance grant-id))
        (ok true)
    )
)

(define-private (update-beneficiary-reputation 
    (beneficiary principal) 
    (grant-id uint) 
    (completion-status uint) 
    (performance-rating uint) 
    (impact-score uint))
    (let
        ((current-rep (default-to 
            {
                reputation-score: u50,
                performance-history: u0,
                total-grants-completed: u0,
                average-performance: u0,
                last-performance-update: u0,
                reputation-tier: u1
            }
            (map-get? beneficiary-reputation beneficiary)))
         (weighted-performance (/ (+ (* completion-status u40) (* performance-rating u35) (* impact-score u25)) u100))
         (new-average (if (is-eq (get total-grants-completed current-rep) u0)
                        weighted-performance
                        (/ (+ (* (get average-performance current-rep) (get total-grants-completed current-rep)) weighted-performance)
                           (+ (get total-grants-completed current-rep) u1))))
         (reputation-adjustment (if (> weighted-performance u70) u5 u0))
         (decay-adjustment (if (> (- stacks-block-height (get last-performance-update current-rep)) u4032) 
                            (var-get reputation-decay-rate) u0))
         (new-reputation (+ (- (get reputation-score current-rep) decay-adjustment) reputation-adjustment))
         (new-tier (if (>= new-reputation u90) 
                     u5 
                     (if (>= new-reputation u80) 
                       u4 
                       (if (>= new-reputation u70) 
                         u3 
                         (if (>= new-reputation u60) 
                           u2 
                           u1))))))
        (map-set beneficiary-reputation
            beneficiary
            {
                reputation-score: new-reputation,
                performance-history: (+ (get performance-history current-rep) u1),
                total-grants-completed: (+ (get total-grants-completed current-rep) u1),
                average-performance: new-average,
                last-performance-update: stacks-block-height,
                reputation-tier: new-tier
            }
        )
        (unwrap-panic (update-reputation-analytics beneficiary completion-status impact-score))
        (ok true)
    )
)

(define-private (update-grant-performance (grant-id uint))
    (let
        ((current-performance (default-to
            {
                success-rate: u0,
                total-beneficiaries: u0,
                average-rating: u0,
                total-ratings: u0,
                performance-score: u0,
                last-updated: u0
            }
            (map-get? grant-performance grant-id)))
         (ratings-data (calculate-grant-ratings grant-id))
         (performance-data (calculate-performance-metrics grant-id))
         (success-rate (get success-rate performance-data))
         (total-grant-beneficiaries (get total-beneficiaries performance-data))
         (average-rating (get average-rating ratings-data))
         (total-ratings (get total-ratings ratings-data))
         (performance-score (/ (+ (* success-rate u50) (* average-rating u30) (* total-ratings u20)) u100)))
        (map-set grant-performance
            grant-id
            {
                success-rate: success-rate,
                total-beneficiaries: total-grant-beneficiaries,
                average-rating: average-rating,
                total-ratings: total-ratings,
                performance-score: performance-score,
                last-updated: stacks-block-height
            }
        )
        (ok true)
    )
)

(define-private (update-reputation-analytics 
    (beneficiary principal) 
    (completion-status uint) 
    (impact-score uint))
    (let
        ((current-analytics (default-to
            {
                grant-count: u0,
                success-count: u0,
                total-impact: u0,
                reputation-trend: u0,
                risk-score: u0,
                last-calculated: u0
            }
            (map-get? reputation-analytics beneficiary)))
         (new-grant-count (+ (get grant-count current-analytics) u1))
         (new-success-count (if (>= completion-status u80) 
                             (+ (get success-count current-analytics) u1)
                             (get success-count current-analytics)))
         (new-total-impact (+ (get total-impact current-analytics) impact-score))
         (success-ratio (if (> new-grant-count u0) (/ (* new-success-count u100) new-grant-count) u0))
         (trend-calculation (if (> success-ratio u70) u1 u0))
         (risk-calculation (if (< success-ratio u50) u1 u0)))
        (map-set reputation-analytics
            beneficiary
            {
                grant-count: new-grant-count,
                success-count: new-success-count,
                total-impact: new-total-impact,
                reputation-trend: trend-calculation,
                risk-score: risk-calculation,
                last-calculated: stacks-block-height
            }
        )
        (ok true)
    )
)

(define-private (calculate-grant-ratings (grant-id uint))
    {
        average-rating: u75,
        total-ratings: u1
    }
)

(define-private (calculate-performance-metrics (grant-id uint))
    {
        success-rate: u80,
        total-beneficiaries: u1
    }
)

(define-read-only (get-grant-performance (grant-id uint))
    (ok (map-get? grant-performance grant-id))
)

(define-read-only (get-beneficiary-reputation (beneficiary principal))
    (ok (map-get? beneficiary-reputation beneficiary))
)

(define-read-only (get-performance-report (grant-id uint) (beneficiary principal))
    (ok (map-get? performance-reports {grant-id: grant-id, beneficiary: beneficiary}))
)

(define-read-only (get-grant-rating (grant-id uint) (rater principal))
    (ok (map-get? grant-ratings {grant-id: grant-id, rater: rater}))
)

(define-read-only (get-reputation-analytics (beneficiary principal))
    (ok (map-get? reputation-analytics beneficiary))
)

(define-read-only (calculate-reputation-tier (reputation-score uint))
    (ok (if (>= reputation-score u90) 
          u5 
          (if (>= reputation-score u80) 
            u4 
            (if (>= reputation-score u70) 
              u3 
              (if (>= reputation-score u60) 
                u2 
                u1)))))
)

(define-read-only (get-performance-summary (grant-id uint))
    (let
        ((performance (map-get? grant-performance grant-id))
         (grant-data (map-get? grants grant-id)))
        (ok {
            grant-exists: (is-some grant-data),
            performance-data: performance,
            has-analytics: (is-some performance)
        })
    )
)

(define-read-only (get-beneficiary-summary (beneficiary principal))
    (let
        ((reputation (map-get? beneficiary-reputation beneficiary))
         (analytics (map-get? reputation-analytics beneficiary))
         (beneficiary-data (map-get? beneficiaries beneficiary)))
        (ok {
            beneficiary-exists: (is-some beneficiary-data),
            reputation-data: reputation,
            analytics-data: analytics
        })
    )
)

(define-constant err-pool-not-found (err u110))
(define-constant err-funding-period-expired (err u111))
(define-constant err-funding-goal-not-met (err u112))
(define-constant err-pool-already-active (err u113))
(define-constant err-insufficient-pool-funds (err u114))
(define-constant err-already-contributed (err u115))
(define-constant err-pool-not-active (err u116))

(define-data-var total-funding-pools uint u0)
(define-data-var pool-contribution-limit uint u10000000)
(define-data-var min-funding-goal uint u1000000)
(define-data-var default-funding-duration uint u1008)

(define-map funding-pools
    uint
    {
        name: (string-ascii 100),
        description: (string-ascii 200),
        funding-goal: uint,
        current-funding: uint,
        contributor-count: uint,
        created-at: uint,
        funding-deadline: uint,
        pool-status: uint,
        creator: principal,
        distribution-per-beneficiary: uint,
        max-beneficiaries: uint
    }
)

(define-map pool-contributors
    {pool-id: uint, contributor: principal}
    {
        contribution-amount: uint,
        contributed-at: uint,
        refund-claimed: bool
    }
)

(define-map pool-beneficiary-claims
    {pool-id: uint, beneficiary: principal}
    {
        claimed-amount: uint,
        claimed-at: uint,
        claim-processed: bool
    }
)

(define-map pool-funding-stats
    uint
    {
        total-contributions: uint,
        successful-funding: bool,
        distribution-started: bool,
        total-distributed: uint,
        remaining-pool-balance: uint,
        refunds-processed: uint
    }
)

(define-map contributor-portfolio
    principal
    {
        total-pools-funded: uint,
        total-amount-contributed: uint,
        successful-pool-count: uint,
        total-refunds-received: uint,
        last-contribution: uint
    }
)

(define-public (create-funding-pool 
    (name (string-ascii 100)) 
    (description (string-ascii 200)) 
    (funding-goal uint) 
    (funding-duration uint) 
    (distribution-per-beneficiary uint) 
    (max-beneficiaries uint))
    (let
        ((pool-id (+ (var-get total-funding-pools) u1)))
        (asserts! (>= funding-goal (var-get min-funding-goal)) err-invalid-amount)
        (asserts! (> distribution-per-beneficiary u0) err-invalid-amount)
        (asserts! (> max-beneficiaries u0) err-invalid-amount)
        (asserts! (> funding-duration u0) err-invalid-amount)
        (map-set funding-pools
            pool-id
            {
                name: name,
                description: description,
                funding-goal: funding-goal,
                current-funding: u0,
                contributor-count: u0,
                created-at: stacks-block-height,
                funding-deadline: (+ stacks-block-height funding-duration),
                pool-status: u1,
                creator: tx-sender,
                distribution-per-beneficiary: distribution-per-beneficiary,
                max-beneficiaries: max-beneficiaries
            }
        )
        (map-set pool-funding-stats
            pool-id
            {
                total-contributions: u0,
                successful-funding: false,
                distribution-started: false,
                total-distributed: u0,
                remaining-pool-balance: u0,
                refunds-processed: u0
            }
        )
        (var-set total-funding-pools pool-id)
        (ok pool-id)
    )
)

(define-public (contribute-to-pool (pool-id uint) (contribution-amount uint))
    (let
        ((pool (unwrap! (map-get? funding-pools pool-id) err-pool-not-found))
         (existing-contribution (map-get? pool-contributors {pool-id: pool-id, contributor: tx-sender}))
         (current-portfolio (default-to
            {
                total-pools-funded: u0,
                total-amount-contributed: u0,
                successful-pool-count: u0,
                total-refunds-received: u0,
                last-contribution: u0
            }
            (map-get? contributor-portfolio tx-sender))))
        (asserts! (is-eq (get pool-status pool) u1) err-pool-not-active)
        (asserts! (<= stacks-block-height (get funding-deadline pool)) err-funding-period-expired)
        (asserts! (is-none existing-contribution) err-already-contributed)
        (asserts! (and (> contribution-amount u0) (<= contribution-amount (var-get pool-contribution-limit))) err-invalid-amount)
        (try! (stx-transfer? contribution-amount tx-sender (as-contract tx-sender)))
        (map-set pool-contributors
            {pool-id: pool-id, contributor: tx-sender}
            {
                contribution-amount: contribution-amount,
                contributed-at: stacks-block-height,
                refund-claimed: false
            }
        )
        (map-set funding-pools
            pool-id
            (merge pool 
                {
                    current-funding: (+ (get current-funding pool) contribution-amount),
                    contributor-count: (+ (get contributor-count pool) u1)
                }
            )
        )
        (map-set contributor-portfolio
            tx-sender
            {
                total-pools-funded: (+ (get total-pools-funded current-portfolio) u1),
                total-amount-contributed: (+ (get total-amount-contributed current-portfolio) contribution-amount),
                successful-pool-count: (get successful-pool-count current-portfolio),
                total-refunds-received: (get total-refunds-received current-portfolio),
                last-contribution: stacks-block-height
            }
        )
        (try! (check-funding-goal-completion pool-id))
        (ok true)
    )
)

(define-public (claim-from-pool (pool-id uint))
    (let
        ((pool (unwrap! (map-get? funding-pools pool-id) err-pool-not-found))
         (beneficiary-data (unwrap! (map-get? beneficiaries tx-sender) err-not-eligible))
         (existing-claim (map-get? pool-beneficiary-claims {pool-id: pool-id, beneficiary: tx-sender}))
         (pool-stats (unwrap! (map-get? pool-funding-stats pool-id) err-pool-not-found)))
        (asserts! (get successful-funding pool-stats) err-funding-goal-not-met)
        (asserts! (get distribution-started pool-stats) err-pool-not-active)
        (asserts! (is-none existing-claim) err-already-claimed)
        (asserts! (>= (get eligibility-score beneficiary-data) (var-get min-eligibility-score)) err-not-eligible)
        (try! (as-contract (stx-transfer? (get distribution-per-beneficiary pool) tx-sender tx-sender)))
        (map-set pool-beneficiary-claims
            {pool-id: pool-id, beneficiary: tx-sender}
            {
                claimed-amount: (get distribution-per-beneficiary pool),
                claimed-at: stacks-block-height,
                claim-processed: true
            }
        )
        (map-set pool-funding-stats
            pool-id
            (merge pool-stats
                {
                    total-distributed: (+ (get total-distributed pool-stats) (get distribution-per-beneficiary pool)),
                    remaining-pool-balance: (- (get remaining-pool-balance pool-stats) (get distribution-per-beneficiary pool))
                }
            )
        )
        (ok true)
    )
)

(define-public (claim-refund (pool-id uint))
    (let
        ((pool (unwrap! (map-get? funding-pools pool-id) err-pool-not-found))
         (contribution (unwrap! (map-get? pool-contributors {pool-id: pool-id, contributor: tx-sender}) err-not-found))
         (pool-stats (unwrap! (map-get? pool-funding-stats pool-id) err-pool-not-found))
         (current-portfolio (unwrap! (map-get? contributor-portfolio tx-sender) err-not-found)))
        (asserts! (> stacks-block-height (get funding-deadline pool)) err-funding-period-expired)
        (asserts! (not (get successful-funding pool-stats)) err-funding-goal-not-met)
        (asserts! (not (get refund-claimed contribution)) err-already-claimed)
        (try! (as-contract (stx-transfer? (get contribution-amount contribution) tx-sender tx-sender)))
        (map-set pool-contributors
            {pool-id: pool-id, contributor: tx-sender}
            (merge contribution {refund-claimed: true})
        )
        (map-set contributor-portfolio
            tx-sender
            (merge current-portfolio
                {
                    total-refunds-received: (+ (get total-refunds-received current-portfolio) (get contribution-amount contribution))
                }
            )
        )
        (map-set pool-funding-stats
            pool-id
            (merge pool-stats
                {
                    refunds-processed: (+ (get refunds-processed pool-stats) u1)
                }
            )
        )
        (ok true)
    )
)

(define-public (activate-pool-distribution (pool-id uint))
    (let
        ((pool (unwrap! (map-get? funding-pools pool-id) err-pool-not-found))
         (pool-stats (unwrap! (map-get? pool-funding-stats pool-id) err-pool-not-found)))
        (asserts! (is-eq tx-sender (get creator pool)) err-owner-only)
        (asserts! (get successful-funding pool-stats) err-funding-goal-not-met)
        (asserts! (not (get distribution-started pool-stats)) err-pool-already-active)
        (map-set pool-funding-stats
            pool-id
            (merge pool-stats
                {
                    distribution-started: true,
                    remaining-pool-balance: (get current-funding pool)
                }
            )
        )
        (ok true)
    )
)

(define-private (check-funding-goal-completion (pool-id uint))
    (let
        ((pool (unwrap! (map-get? funding-pools pool-id) err-pool-not-found))
         (pool-stats (unwrap! (map-get? pool-funding-stats pool-id) err-pool-not-found)))
        (if (>= (get current-funding pool) (get funding-goal pool))
            (begin
                (map-set pool-funding-stats
                    pool-id
                    (merge pool-stats {successful-funding: true})
                )
                (map-set funding-pools
                    pool-id
                    (merge pool {pool-status: u2})
                )
                (ok true)
            )
            (ok false)
        )
    )
)

(define-private (update-contributor-success-count (contributor principal))
    (let
        ((current-portfolio (unwrap! (map-get? contributor-portfolio contributor) err-not-found)))
        (map-set contributor-portfolio
            contributor
            (merge current-portfolio
                {
                    successful-pool-count: (+ (get successful-pool-count current-portfolio) u1)
                }
            )
        )
        (ok true)
    )
)

(define-read-only (get-funding-pool (pool-id uint))
    (ok (map-get? funding-pools pool-id))
)

(define-read-only (get-pool-contribution (pool-id uint) (contributor principal))
    (ok (map-get? pool-contributors {pool-id: pool-id, contributor: contributor}))
)

(define-read-only (get-pool-claim (pool-id uint) (beneficiary principal))
    (ok (map-get? pool-beneficiary-claims {pool-id: pool-id, beneficiary: beneficiary}))
)

(define-read-only (get-pool-stats (pool-id uint))
    (ok (map-get? pool-funding-stats pool-id))
)

(define-read-only (get-contributor-portfolio (contributor principal))
    (ok (map-get? contributor-portfolio contributor))
)

(define-read-only (calculate-pool-success-rate (pool-id uint))
    (let
        ((pool (map-get? funding-pools pool-id))
         (pool-stats (map-get? pool-funding-stats pool-id)))
        (ok {
            pool-exists: (is-some pool),
            funding-successful: (if (is-some pool-stats) 
                                  (get successful-funding (unwrap-panic pool-stats)) 
                                  false),
            completion-percentage: (if (and (is-some pool) (is-some pool-stats))
                                     (let ((pool-data (unwrap-panic pool)))
                                       (/ (* (get current-funding pool-data) u100) (get funding-goal pool-data)))
                                     u0)
        })
    )
)

(define-read-only (get-pool-funding-summary (pool-id uint))
    (let
        ((pool (map-get? funding-pools pool-id))
         (pool-stats (map-get? pool-funding-stats pool-id)))
        (ok {
            pool-data: pool,
            funding-stats: pool-stats,
            is-active: (if (is-some pool) 
                        (is-eq (get pool-status (unwrap-panic pool)) u1) 
                        false)
        })
    )
)


