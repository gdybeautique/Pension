# Pension – Decentralized Retirement Fund Management System 💰🏦

## Description

A **sophisticated pension management protocol** for decentralized retirement planning.
Supports **pension plans, member enrollment, automated contributions, employer matching, vesting schedules, benefit projections, withdrawals, investment allocations, and actuarial tracking**.

## Installation / Deployment

```sh
clarinet check
clarinet deploy
```

## Features

* **Plan Management** → Create and manage **Defined Benefit, Defined Contribution, and Hybrid plans**
* **Member Enrollment** → Join plans with salary, age, and beneficiaries
* **Contributions** → Employee, employer, and voluntary contributions with platform fees & matching
* **Withdrawals** → Retirement withdrawals, early withdrawals with penalties, and emergency withdrawals
* **Investment Strategies** → Conservative, Moderate, Aggressive, and Target-Date allocations
* **Benefit Calculations** → Projected pension income, vesting, early retirement penalties
* **Automatic Contributions** → Salary-based deductions with frequency & escalation
* **Administration** → Sponsor-controlled plan status, platform fee adjustments, compliance tracking

## Usage

### Plans

* `create-pension-plan(...)` → Create a new pension plan
* `update-plan-status(plan-id, status)` → Activate/Suspend plan

### Members

* `enroll-member(plan-id, dob, salary, beneficiaries)` → Enroll in a plan
* `get-member(member-id)` → Retrieve member details

### Contributions

* `make-contribution(member-id, type, amount)` → Add funds (employee, employer, voluntary)
* `setup-automatic-contributions(member-id, %, frequency, escalation)` → Enable auto-deductions

### Withdrawals

* `request-withdrawal(member-id, amount, type, emergency)` → Request payout with penalties/taxes applied

### Investments

* `update-investment-allocation(member-id, allocation)` → Rebalance portfolio allocation

### Calculations & Projections

* `calculate-vested-amount(member-id)` → Compute vested balance
* `calculate-retirement-benefit(member-id)` → Annual pension projection
* `project-retirement-income(member-id, age)` → Future income estimate

### Read-Only Queries

* `get-plan(plan-id)` → Pension plan details
* `get-benefit-calculation(member-id)` → Latest actuarial calculation
* `get-plan-funding-status(plan-id)` → Funding ratio & surplus/deficit
* `get-platform-stats()` → Global stats (plans, members, AUM, fees)

### Administration (Owner Only)

* `update-platform-parameters(...)` → Adjust fees, penalties, retirement age, emergency withdrawal rules

---

🕰️ **Pension brings decentralized retirement planning to the blockchain – secure, flexible, and automated.**
