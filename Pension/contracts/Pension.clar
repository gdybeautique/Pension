;; Pension - Decentralized Retirement Fund Management System
;; A sophisticated system for retirement planning, automated contributions, and benefit calculations

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u1000))
(define-constant ERR_PLAN_NOT_FOUND (err u1001))
(define-constant ERR_MEMBER_NOT_FOUND (err u1002))
(define-constant ERR_INSUFFICIENT_FUNDS (err u1003))
(define-constant ERR_NOT_VESTED (err u1004))
(define-constant ERR_EARLY_WITHDRAWAL (err u1005))
(define-constant ERR_INVALID_CONTRIBUTION (err u1006))
(define-constant ERR_PLAN_SUSPENDED (err u1007))
(define-constant ERR_RETIREMENT_AGE_NOT_MET (err u1008))
(define-constant ERR_INVALID_BENEFICIARY (err u1009))
(define-constant ERR_WITHDRAWAL_LIMIT_EXCEEDED (err u1010))
(define-constant ERR_INVALID_ALLOCATION (err u1011))
(define-constant ERR_PLAN_FULL (err u1012))

;; Plan types
(define-constant PLAN_DEFINED_BENEFIT u0)
(define-constant PLAN_DEFINED_CONTRIBUTION u1)
(define-constant PLAN_HYBRID u2)

;; Contribution types
(define-constant CONTRIBUTION_EMPLOYEE u0)
(define-constant CONTRIBUTION_EMPLOYER u1)
(define-constant CONTRIBUTION_VOLUNTARY u2)

;; Investment strategies
(define-constant STRATEGY_CONSERVATIVE u0)
(define-constant STRATEGY_MODERATE u1)
(define-constant STRATEGY_AGGRESSIVE u2)
(define-constant STRATEGY_TARGET_DATE u3)

;; Data Variables
(define-data-var next-plan-id uint u1)
(define-data-var next-member-id uint u1)
(define-data-var platform-fee uint u50) ;; 0.5% in basis points
(define-data-var early-withdrawal-penalty uint u1000) ;; 10% penalty
(define-data-var minimum-retirement-age uint u62) ;; 62 years
(define-data-var maximum-plan-members uint u10000)
(define-data-var total-assets-under-management uint u0)
(define-data-var emergency-withdrawal-enabled bool true)

;; Data Maps
(define-map pension-plans
    { plan-id: uint }
    {
        plan-name: (string-utf8 128),
        plan-sponsor: principal,
        plan-type: uint,
        minimum-age: uint,
        retirement-age: uint,
        vesting-period: uint,
        employer-match-rate: uint,
        max-annual-contribution: uint,
        total-assets: uint,
        active-members: uint,
        total-contributions: uint,
        total-benefits-paid: uint,
        investment-strategy: uint,
        created-at: uint,
        last-valuation: uint,
        plan-status: bool,
        benefit-formula: (string-utf8 256)
    }
)

(define-map plan-members
    { member-id: uint }
    {
        member-address: principal,
        plan-id: uint,
        date-of-birth: uint,
        hire-date: uint,
        salary: uint,
        total-contributions: uint,
        employer-contributions: uint,
        vested-amount: uint,
        investment-allocation: (list 4 uint),
        beneficiaries: (list 3 principal),
        retirement-date: (optional uint),
        last-contribution: uint,
        contribution-frequency: uint,
        active: bool
    }
)

(define-map contribution-history
    { member-id: uint, contribution-id: uint }
    {
        contribution-type: uint,
        amount: uint,
        contribution-date: uint,
        plan-year: uint,
        investment-gains: uint,
        vesting-schedule: uint
    }
)

(define-map benefit-calculations
    { member-id: uint }
    {
        projected-benefit: uint,
        accrued-benefit: uint,
        years-of-service: uint,
        average-salary: uint,
        benefit-multiplier: uint,
        early-retirement-reduction: uint,
        last-calculation: uint,
        assumptions-used: (list 5 uint)
    }
)

(define-map investment-portfolios
    { plan-id: uint, strategy: uint }
    {
        asset-allocation: (list 10 uint),
        current-value: uint,
        annual-return: int,
        risk-score: uint,
        rebalance-frequency: uint,
        last-rebalance: uint,
        expense-ratio: uint,
        benchmark: (string-ascii 32)
    }
)

(define-map withdrawal-requests
    { request-id: uint }
    {
        member-id: uint,
        request-amount: uint,
        withdrawal-type: uint,
        request-date: uint,
        approval-date: (optional uint),
        processed-date: (optional uint),
        penalty-amount: uint,
        tax-withholding: uint,
        approved: bool,
        emergency: bool
    }
)

(define-map actuarial-assumptions
    { plan-id: uint }
    {
        discount-rate: uint,
        mortality-table: (string-ascii 32),
        salary-growth-rate: uint,
        inflation-rate: uint,
        retirement-rate: uint,
        turnover-rate: uint,
        last-updated: uint,
        assumptions-source: principal
    }
)

(define-map employer-contributions
    { plan-id: uint, year: uint }
    {
        required-contribution: uint,
        actual-contribution: uint,
        contribution-deadline: uint,
        penalty-assessed: uint,
        funding-ratio: uint,
        contribution-status: bool
    }
)

(define-map plan-administration
    { plan-id: uint }
    {
        administrator: principal,
        trustee: principal,
        actuary: principal,
        auditor: principal,
        investment-manager: principal,
        annual-audit-date: uint,
        compliance-status: bool,
        fiduciary-insurance: uint
    }
)

(define-map automatic-contributions
    { member-id: uint }
    {
        auto-deduction-enabled: bool,
        contribution-percentage: uint,
        contribution-amount: uint,
        frequency: uint,
        next-contribution-date: uint,
        escalation-rate: uint,
        max-contribution-rate: uint
    }
)

;; Read-only functions
(define-read-only (get-plan (plan-id uint))
    (map-get? pension-plans { plan-id: plan-id })
)

(define-read-only (get-member (member-id uint))
    (map-get? plan-members { member-id: member-id })
)

(define-read-only (get-benefit-calculation (member-id uint))
    (map-get? benefit-calculations { member-id: member-id })
)

(define-read-only (get-contribution-history (member-id uint) (contribution-id uint))
    (map-get? contribution-history { member-id: member-id, contribution-id: contribution-id })
)

(define-read-only (calculate-vested-amount (member-id uint))
    (match (map-get? plan-members { member-id: member-id })
        member-data
        (match (map-get? pension-plans { plan-id: (get plan-id member-data) })
            plan-data
            (let (
                (years-of-service (/ (- stacks-block-height (get hire-date member-data)) u52560))
                (vesting-period (get vesting-period plan-data))
                (total-contributions (get total-contributions member-data))
                (employer-contrib (get employer-contributions member-data))
                (vesting-percentage (if (>= years-of-service vesting-period)
                                      u100
                                      (/ (* years-of-service u100) vesting-period)))
            )
                (ok (+ total-contributions (/ (* employer-contrib vesting-percentage) u100)))
            )
            ERR_PLAN_NOT_FOUND
        )
        ERR_MEMBER_NOT_FOUND
    )
)

(define-read-only (calculate-retirement-benefit (member-id uint))
    (match (map-get? plan-members { member-id: member-id })
        member-data
        (match (map-get? pension-plans { plan-id: (get plan-id member-data) })
            plan-data
            (let (
                (years-of-service (/ (- stacks-block-height (get hire-date member-data)) u52560))
                (current-salary (get salary member-data))
                (benefit-multiplier u150) ;; 1.5% per year of service
                (annual-benefit (/ (* (* current-salary benefit-multiplier) years-of-service) u10000))
            )
                (if (is-eq (get plan-type plan-data) PLAN_DEFINED_BENEFIT)
                    (ok annual-benefit)
                    (calculate-vested-amount member-id) ;; For DC plans, return account balance
                )
            )
            ERR_PLAN_NOT_FOUND
        )
        ERR_MEMBER_NOT_FOUND
    )
)

(define-read-only (get-early-retirement-penalty (member-id uint) (withdrawal-amount uint))
    (match (map-get? plan-members { member-id: member-id })
        member-data
        (let (
            (current-age (calculate-age (get date-of-birth member-data)))
            (minimum-age (var-get minimum-retirement-age))
            (penalty-rate (var-get early-withdrawal-penalty))
        )
            (if (< current-age minimum-age)
                (ok (/ (* withdrawal-amount penalty-rate) u10000))
                (ok u0)
            )
        )
        ERR_MEMBER_NOT_FOUND
    )
)

(define-read-only (calculate-age (date-of-birth uint))
    ;; Simplified age calculation - in practice would use actual date arithmetic
    (/ (- stacks-block-height date-of-birth) u52560) ;; Approximate blocks per year
)

(define-read-only (get-plan-funding-status (plan-id uint))
    (match (map-get? pension-plans { plan-id: plan-id })
        plan-data
        (let (
            (total-assets (get total-assets plan-data))
            (total-liabilities (get total-benefits-paid plan-data)) ;; Simplified
            (funding-ratio (if (> total-liabilities u0)
                             (/ (* total-assets u10000) total-liabilities)
                             u10000))
        )
            {
                funding-ratio: funding-ratio,
                assets: total-assets,
                liabilities: total-liabilities,
                surplus-deficit: (if (> total-assets total-liabilities)
                                   (- total-assets total-liabilities)
                                   u0)
            }
        )
        { funding-ratio: u0, assets: u0, liabilities: u0, surplus-deficit: u0 }
    )
)

(define-read-only (project-retirement-income (member-id uint) (target-retirement-age uint))
    (match (map-get? plan-members { member-id: member-id })
        member-data
        (let (
            (current-age (calculate-age (get date-of-birth member-data)))
            (years-to-retirement (- target-retirement-age current-age))
            (current-balance (unwrap-panic (calculate-vested-amount member-id)))
            (annual-contribution u50000) ;; Assumed annual contribution
            (investment-return u7) ;; 7% annual return
            (future-value (calculate-future-value current-balance annual-contribution years-to-retirement investment-return))
            (annual-withdrawal (/ future-value u25)) ;; 4% withdrawal rule
        )
            {
                projected-balance: future-value,
                projected-annual-income: annual-withdrawal,
                years-to-retirement: years-to-retirement,
                monthly-income: (/ annual-withdrawal u12)
            }
        )
        { projected-balance: u0, projected-annual-income: u0, years-to-retirement: u0, monthly-income: u0 }
    )
)

(define-read-only (get-platform-stats)
    {
        total-plans: (- (var-get next-plan-id) u1),
        total-members: (- (var-get next-member-id) u1),
        assets-under-management: (var-get total-assets-under-management),
        platform-fee: (var-get platform-fee),
        minimum-retirement-age: (var-get minimum-retirement-age)
    }
)

;; Private functions
(define-private (calculate-future-value (present-value uint) (annual-payment uint) (years uint) (interest-rate uint))
    ;; Simplified future value calculation
    (let (
        (compound-factor (+ u100 interest-rate))
        (future-pv (* present-value (pow compound-factor years)))
        (annuity-factor (/ (* annual-payment (- (pow compound-factor years) u1)) interest-rate))
    )
        (+ future-pv annuity-factor)
    )
)

(define-private (update-plan-assets (plan-id uint) (amount int))
    (match (map-get? pension-plans { plan-id: plan-id })
        plan-data
        (let (
            (current-assets (get total-assets plan-data))
            (new-assets (if (> amount 0)
                          (+ current-assets (to-uint amount))
                          (if (> current-assets (to-uint (- 0 amount)))
                              (- current-assets (to-uint (- 0 amount)))
                              u0)))
        )
            (map-set pension-plans
                { plan-id: plan-id }
                (merge plan-data { total-assets: new-assets })
            )
            true
        )
        false
    )
)

(define-private (calculate-employer-match (salary uint) (contribution-rate uint) (match-rate uint))
    (let (
        (employee-contribution (/ (* salary contribution-rate) u10000))
        (employer-match (/ (* employee-contribution match-rate) u100))
    )
        employer-match
    )
)

;; Public functions

;; Plan Management
(define-public (create-pension-plan 
    (plan-name (string-utf8 128))
    (plan-type uint)
    (minimum-age uint)
    (retirement-age uint)
    (vesting-period uint)
    (employer-match-rate uint)
    (max-annual-contribution uint)
    (benefit-formula (string-utf8 256))
)
    (let (
        (plan-id (var-get next-plan-id))
    )
        (asserts! (<= plan-type PLAN_HYBRID) ERR_INVALID_ALLOCATION)
        (asserts! (< minimum-age retirement-age) ERR_INVALID_CONTRIBUTION)
        (asserts! (<= employer-match-rate u100) ERR_INVALID_ALLOCATION)
        
        (map-set pension-plans
            { plan-id: plan-id }
            {
                plan-name: plan-name,
                plan-sponsor: tx-sender,
                plan-type: plan-type,
                minimum-age: minimum-age,
                retirement-age: retirement-age,
                vesting-period: vesting-period,
                employer-match-rate: employer-match-rate,
                max-annual-contribution: max-annual-contribution,
                total-assets: u0,
                active-members: u0,
                total-contributions: u0,
                total-benefits-paid: u0,
                investment-strategy: STRATEGY_MODERATE,
                created-at: stacks-block-height,
                last-valuation: stacks-block-height,
                plan-status: true,
                benefit-formula: benefit-formula
            }
        )
        
        (map-set plan-administration
            { plan-id: plan-id }
            {
                administrator: tx-sender,
                trustee: tx-sender,
                actuary: tx-sender,
                auditor: tx-sender,
                investment-manager: tx-sender,
                annual-audit-date: (+ stacks-block-height u52560),
                compliance-status: true,
                fiduciary-insurance: u1000000
            }
        )
        
        (var-set next-plan-id (+ plan-id u1))
        (ok plan-id)
    )
)

;; Member Enrollment
(define-public (enroll-member 
    (plan-id uint)
    (date-of-birth uint)
    (salary uint)
    (beneficiaries (list 3 principal))
)
    (let (
        (member-id (var-get next-member-id))
        (plan-data (unwrap! (map-get? pension-plans { plan-id: plan-id }) ERR_PLAN_NOT_FOUND))
        (member-age (calculate-age date-of-birth))
    )
        (asserts! (get plan-status plan-data) ERR_PLAN_SUSPENDED)
        (asserts! (>= member-age (get minimum-age plan-data)) ERR_UNAUTHORIZED)
        (asserts! (< (get active-members plan-data) (var-get maximum-plan-members)) ERR_PLAN_FULL)
        
        (map-set plan-members
            { member-id: member-id }
            {
                member-address: tx-sender,
                plan-id: plan-id,
                date-of-birth: date-of-birth,
                hire-date: stacks-block-height,
                salary: salary,
                total-contributions: u0,
                employer-contributions: u0,
                vested-amount: u0,
                investment-allocation: (list STRATEGY_MODERATE),
                beneficiaries: beneficiaries,
                retirement-date: none,
                last-contribution: u0,
                contribution-frequency: u4032, ;; Monthly
                active: true
            }
        )
        
        ;; Update plan member count
        (map-set pension-plans
            { plan-id: plan-id }
            (merge plan-data { active-members: (+ (get active-members plan-data) u1) })
        )
        
        (var-set next-member-id (+ member-id u1))
        (ok member-id)
    )
)

;; Contributions
(define-public (make-contribution (member-id uint) (contribution-type uint) (amount uint))
    (let (
        (member-data (unwrap! (map-get? plan-members { member-id: member-id }) ERR_MEMBER_NOT_FOUND))
        (plan-data (unwrap! (map-get? pension-plans { plan-id: (get plan-id member-data) }) ERR_PLAN_NOT_FOUND))
        (platform-fee-amount (/ (* amount (var-get platform-fee)) u10000))
        (net-contribution (- amount platform-fee-amount))
    )
        (asserts! (is-eq tx-sender (get member-address member-data)) ERR_UNAUTHORIZED)
        (asserts! (get plan-status plan-data) ERR_PLAN_SUSPENDED)
        (asserts! (> amount u0) ERR_INVALID_CONTRIBUTION)
        (asserts! (<= contribution-type CONTRIBUTION_VOLUNTARY) ERR_INVALID_CONTRIBUTION)
        
        ;; Transfer contribution
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
        (try! (as-contract (stx-transfer? platform-fee-amount tx-sender CONTRACT_OWNER)))
        
        ;; Calculate employer match if applicable
        (let (
            (employer-match (if (is-eq contribution-type CONTRIBUTION_EMPLOYEE)
                              (calculate-employer-match (get salary member-data) 
                                                       (/ (* amount u10000) (get salary member-data))
                                                       (get employer-match-rate plan-data))
                              u0))
        )
            ;; Update member contributions
            (map-set plan-members
                { member-id: member-id }
                (merge member-data {
                    total-contributions: (+ (get total-contributions member-data) net-contribution),
                    employer-contributions: (+ (get employer-contributions member-data) employer-match),
                    last-contribution: stacks-block-height
                })
            )
            
            ;; Update plan totals
            (map-set pension-plans
                { plan-id: (get plan-id member-data) }
                (merge plan-data {
                    total-contributions: (+ (get total-contributions plan-data) net-contribution),
                    total-assets: (+ (get total-assets plan-data) net-contribution employer-match)
                })
            )
            
            (var-set total-assets-under-management 
                    (+ (var-get total-assets-under-management) net-contribution employer-match))
        )
        
        (ok net-contribution)
    )
)

;; Withdrawal and Benefits
(define-public (request-withdrawal (member-id uint) (amount uint) (withdrawal-type uint) (emergency bool))
    (let (
        (member-data (unwrap! (map-get? plan-members { member-id: member-id }) ERR_MEMBER_NOT_FOUND))
        (vested-amount (unwrap! (calculate-vested-amount member-id) ERR_MEMBER_NOT_FOUND))
        (member-age (calculate-age (get date-of-birth member-data)))
        (penalty-amount (unwrap! (get-early-retirement-penalty member-id amount) ERR_MEMBER_NOT_FOUND))
    )
        (asserts! (is-eq tx-sender (get member-address member-data)) ERR_UNAUTHORIZED)
        (asserts! (<= amount vested-amount) ERR_INSUFFICIENT_FUNDS)
        
        ;; Check age requirements unless emergency
        (if (not emergency)
            (asserts! (>= member-age (var-get minimum-retirement-age)) ERR_EARLY_WITHDRAWAL)
            (asserts! (var-get emergency-withdrawal-enabled) ERR_UNAUTHORIZED)
        )
        
        ;; Process withdrawal
        (let (
            (net-withdrawal (- amount penalty-amount))
            (tax-withholding (/ (* amount u2000) u10000)) ;; 20% tax withholding
            (final-amount (- net-withdrawal tax-withholding))
        )
            ;; Transfer funds
            (try! (as-contract (stx-transfer? final-amount tx-sender (get member-address member-data))))
            (try! (as-contract (stx-transfer? tax-withholding tx-sender CONTRACT_OWNER))) ;; Tax to treasury
            
            ;; Update member balance
            (map-set plan-members
                { member-id: member-id }
                (merge member-data {
                    vested-amount: (- vested-amount amount)
                })
            )
            
            ;; Update plan assets
            (update-plan-assets (get plan-id member-data) (- 0 (to-int amount)))
        )
        
        (ok amount)
    )
)

;; Investment Management
(define-public (update-investment-allocation (member-id uint) (new-allocation (list 4 uint)))
    (let (
        (member-data (unwrap! (map-get? plan-members { member-id: member-id }) ERR_MEMBER_NOT_FOUND))
        (total-allocation (fold + new-allocation u0))
    )
        (asserts! (is-eq tx-sender (get member-address member-data)) ERR_UNAUTHORIZED)
        (asserts! (is-eq total-allocation u100) ERR_INVALID_ALLOCATION)
        
        (map-set plan-members
            { member-id: member-id }
            (merge member-data { investment-allocation: new-allocation })
        )
        (ok true)
    )
)

(define-public (setup-automatic-contributions 
    (member-id uint)
    (contribution-percentage uint)
    (frequency uint)
    (escalation-rate uint)
)
    (let (
        (member-data (unwrap! (map-get? plan-members { member-id: member-id }) ERR_MEMBER_NOT_FOUND))
    )
        (asserts! (is-eq tx-sender (get member-address member-data)) ERR_UNAUTHORIZED)
        (asserts! (<= contribution-percentage u5000) ERR_INVALID_CONTRIBUTION) ;; Max 50%
        (asserts! (<= escalation-rate u1000) ERR_INVALID_CONTRIBUTION) ;; Max 10% annual increase
        
        (map-set automatic-contributions
            { member-id: member-id }
            {
                auto-deduction-enabled: true,
                contribution-percentage: contribution-percentage,
                contribution-amount: (/ (* (get salary member-data) contribution-percentage) u10000),
                frequency: frequency,
                next-contribution-date: (+ stacks-block-height frequency),
                escalation-rate: escalation-rate,
                max-contribution-rate: u5000
            }
        )
        (ok true)
    )
)

;; Administration
(define-public (update-plan-status (plan-id uint) (new-status bool))
    (let (
        (plan-data (unwrap! (map-get? pension-plans { plan-id: plan-id }) ERR_PLAN_NOT_FOUND))
    )
        (asserts! (is-eq tx-sender (get plan-sponsor plan-data)) ERR_UNAUTHORIZED)
        
        (map-set pension-plans
            { plan-id: plan-id }
            (merge plan-data { plan-status: new-status })
        )
        (ok new-status)
    )
)

(define-public (update-platform-parameters 
    (new-platform-fee uint)
    (new-early-withdrawal-penalty uint)
    (new-minimum-retirement-age uint)
    (new-emergency-withdrawal-enabled bool)
)
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (<= new-platform-fee u500) ERR_INVALID_CONTRIBUTION) ;; Max 5%
        (asserts! (<= new-early-withdrawal-penalty u2500) ERR_INVALID_CONTRIBUTION) ;; Max 25%
        
        (var-set platform-fee new-platform-fee)
        (var-set early-withdrawal-penalty new-early-withdrawal-penalty)
        (var-set minimum-retirement-age new-minimum-retirement-age)
        (var-set emergency-withdrawal-enabled new-emergency-withdrawal-enabled)
        (ok true)
    )
)