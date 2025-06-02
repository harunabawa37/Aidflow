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