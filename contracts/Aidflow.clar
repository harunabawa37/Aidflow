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