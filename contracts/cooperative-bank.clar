;; Cooperative Banking Services Smart Contract
;; Implements member-owned financial institution with democratic governance,
;; profit sharing, local lending, and community investment tracking.

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INSUFFICIENT_FUNDS (err u101))
(define-constant ERR_MEMBER_NOT_FOUND (err u102))
(define-constant ERR_MEMBER_ALREADY_EXISTS (err u103))
(define-constant ERR_LOAN_NOT_FOUND (err u104))
(define-constant ERR_LOAN_ALREADY_APPROVED (err u105))
(define-constant ERR_INVALID_AMOUNT (err u106))
(define-constant ERR_VOTING_PERIOD_ENDED (err u107))
(define-constant ERR_ALREADY_VOTED (err u108))
(define-constant MIN_MEMBERSHIP_FEE u1000000) ;; 1 STX minimum
(define-constant VOTING_PERIOD u4320) ;; ~30 days in blocks

;; Data Variables
(define-data-var total-members uint u0)
(define-data-var total-deposits uint u0)
(define-data-var total-loans uint u0)
(define-data-var profit-pool uint u0)
(define-data-var next-loan-id uint u1)
(define-data-var next-proposal-id uint u1)

;; Member structure
(define-map members principal {
  member-id: uint,
  deposit-balance: uint,
  loan-balance: uint,
  membership-date: uint,
  voting-power: uint,
  is-active: bool
})

;; Loan structure
(define-map loans uint {
  borrower: principal,
  amount: uint,
  interest-rate: uint, ;; basis points (e.g., 500 = 5%)
  term-blocks: uint,
  start-block: uint,
  is-approved: bool,
  is-repaid: bool,
  collateral: uint
})

;; Governance proposals
(define-map proposals uint {
  proposer: principal,
  title: (string-ascii 100),
  description: (string-ascii 500),
  proposal-type: (string-ascii 20), ;; "loan", "policy", "investment"
  target-amount: uint,
  votes-for: uint,
  votes-against: uint,
  voting-deadline: uint,
  is-executed: bool
})

;; Member votes tracking
(define-map member-votes {proposal-id: uint, voter: principal} bool)

;; Community investments
(define-map investments principal {
  amount: uint,
  purpose: (string-ascii 200),
  date: uint,
  is-active: bool
})

;; Read-only functions

;; Get member information
(define-read-only (get-member (member principal))
  (map-get? members member)
)

;; Get loan information
(define-read-only (get-loan (loan-id uint))
  (map-get? loans loan-id)
)

;; Get proposal information
(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals proposal-id)
)

;; Get bank statistics
(define-read-only (get-bank-stats)
  {
    total-members: (var-get total-members),
    total-deposits: (var-get total-deposits),
    total-loans: (var-get total-loans),
    profit-pool: (var-get profit-pool)
  }
)

;; Calculate member voting power based on deposit and membership length
(define-read-only (calculate-voting-power (member principal))
  (match (map-get? members member)
    member-data 
    (let (
      (deposit-weight (/ (get deposit-balance member-data) u1000000)) ;; 1 vote per STX
      (membership-weight (if (> burn-block-height (get membership-date member-data))
                           (/ (- burn-block-height (get membership-date member-data)) u144)
                           u0)) ;; bonus for tenure
    )
    (+ deposit-weight membership-weight)
    )
    u0
  )
)

;; Public functions

;; Join as a member with initial deposit
(define-public (join-as-member)
  (let (
    (member-exists (is-some (map-get? members tx-sender)))
    (deposit-amount (stx-get-balance tx-sender))
  )
  (asserts! (not member-exists) ERR_MEMBER_ALREADY_EXISTS)
  (asserts! (>= deposit-amount MIN_MEMBERSHIP_FEE) ERR_INSUFFICIENT_FUNDS)
  
  (try! (stx-transfer? MIN_MEMBERSHIP_FEE tx-sender (as-contract tx-sender)))
  
  (map-set members tx-sender {
    member-id: (+ (var-get total-members) u1),
    deposit-balance: MIN_MEMBERSHIP_FEE,
    loan-balance: u0,
    membership-date: burn-block-height,
    voting-power: (calculate-voting-power tx-sender),
    is-active: true
  })
  
  (var-set total-members (+ (var-get total-members) u1))
  (var-set total-deposits (+ (var-get total-deposits) MIN_MEMBERSHIP_FEE))
  
  (ok true)
  )
)

;; Make additional deposits
(define-public (make-deposit (amount uint))
  (let (
    (member-data (unwrap! (map-get? members tx-sender) ERR_MEMBER_NOT_FOUND))
    (new-balance (+ (get deposit-balance member-data) amount))
  )
  (asserts! (> amount u0) ERR_INVALID_AMOUNT)
  
  (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
  
  (map-set members tx-sender 
    (merge member-data {
      deposit-balance: new-balance,
      voting-power: (calculate-voting-power tx-sender)
    })
  )
  
  (var-set total-deposits (+ (var-get total-deposits) amount))
  (ok new-balance)
  )
)

;; Request a loan
(define-public (request-loan (amount uint) (interest-rate uint) (term-blocks uint) (collateral uint))
  (let (
    (member-data (unwrap! (map-get? members tx-sender) ERR_MEMBER_NOT_FOUND))
    (loan-id (var-get next-loan-id))
  )
  (asserts! (> amount u0) ERR_INVALID_AMOUNT)
  (asserts! (get is-active member-data) ERR_UNAUTHORIZED)
  
  ;; Create loan proposal for governance
  (map-set loans loan-id {
    borrower: tx-sender,
    amount: amount,
    interest-rate: interest-rate,
    term-blocks: term-blocks,
    start-block: u0,
    is-approved: false,
    is-repaid: false,
    collateral: collateral
  })
  
  (var-set next-loan-id (+ loan-id u1))
  (ok loan-id)
  )
)

;; Create governance proposal
(define-public (create-proposal (title (string-ascii 100)) (description (string-ascii 500)) 
                               (proposal-type (string-ascii 20)) (target-amount uint))
  (let (
    (member-data (unwrap! (map-get? members tx-sender) ERR_MEMBER_NOT_FOUND))
    (proposal-id (var-get next-proposal-id))
  )
  (asserts! (get is-active member-data) ERR_UNAUTHORIZED)
  
  (map-set proposals proposal-id {
    proposer: tx-sender,
    title: title,
    description: description,
    proposal-type: proposal-type,
    target-amount: target-amount,
    votes-for: u0,
    votes-against: u0,
    voting-deadline: (+ burn-block-height VOTING_PERIOD),
    is-executed: false
  })
  
  (var-set next-proposal-id (+ proposal-id u1))
  (ok proposal-id)
  )
)

;; Vote on proposal
(define-public (vote-on-proposal (proposal-id uint) (vote-for bool))
  (let (
    (member-data (unwrap! (map-get? members tx-sender) ERR_MEMBER_NOT_FOUND))
    (proposal-data (unwrap! (map-get? proposals proposal-id) ERR_UNAUTHORIZED))
    (voting-power (get voting-power member-data))
    (has-voted (is-some (map-get? member-votes {proposal-id: proposal-id, voter: tx-sender})))
  )
  (asserts! (get is-active member-data) ERR_UNAUTHORIZED)
  (asserts! (not has-voted) ERR_ALREADY_VOTED)
  (asserts! (<= burn-block-height (get voting-deadline proposal-data)) ERR_VOTING_PERIOD_ENDED)
  
  ;; Record the vote
  (map-set member-votes {proposal-id: proposal-id, voter: tx-sender} vote-for)
  
  ;; Update vote counts
  (if vote-for
    (map-set proposals proposal-id 
      (merge proposal-data {votes-for: (+ (get votes-for proposal-data) voting-power)}))
    (map-set proposals proposal-id 
      (merge proposal-data {votes-against: (+ (get votes-against proposal-data) voting-power)}))
  )
  
  (ok true)
  )
)

;; Approve loan (admin function for simplicity)
(define-public (approve-loan (loan-id uint))
  (let (
    (loan-data (unwrap! (map-get? loans loan-id) ERR_LOAN_NOT_FOUND))
    (member-data (unwrap! (map-get? members tx-sender) ERR_MEMBER_NOT_FOUND))
  )
  (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
  (asserts! (not (get is-approved loan-data)) ERR_LOAN_ALREADY_APPROVED)
  
  ;; Transfer loan amount to borrower
  (try! (as-contract (stx-transfer? (get amount loan-data) tx-sender (get borrower loan-data))))
  
  ;; Update loan status
  (map-set loans loan-id 
    (merge loan-data {
      is-approved: true,
      start-block: burn-block-height
    })
  )
  
  ;; Update member loan balance
  (let (
    (borrower-data (unwrap! (map-get? members (get borrower loan-data)) ERR_MEMBER_NOT_FOUND))
  )
  (map-set members (get borrower loan-data)
    (merge borrower-data {
      loan-balance: (+ (get loan-balance borrower-data) (get amount loan-data))
    })
  )
  )
  
  (var-set total-loans (+ (var-get total-loans) (get amount loan-data)))
  (ok true)
  )
)

;; Repay loan
(define-public (repay-loan (loan-id uint) (amount uint))
  (let (
    (loan-data (unwrap! (map-get? loans loan-id) ERR_LOAN_NOT_FOUND))
    (member-data (unwrap! (map-get? members tx-sender) ERR_MEMBER_NOT_FOUND))
    (interest-amount (/ (* (get amount loan-data) (get interest-rate loan-data)) u10000))
    (total-repayment (+ (get amount loan-data) interest-amount))
  )
  (asserts! (is-eq tx-sender (get borrower loan-data)) ERR_UNAUTHORIZED)
  (asserts! (get is-approved loan-data) ERR_UNAUTHORIZED)
  (asserts! (not (get is-repaid loan-data)) ERR_UNAUTHORIZED)
  (asserts! (>= amount total-repayment) ERR_INSUFFICIENT_FUNDS)
  
  ;; Transfer repayment to contract
  (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
  
  ;; Mark loan as repaid
  (map-set loans loan-id (merge loan-data {is-repaid: true}))
  
  ;; Update member loan balance
  (map-set members tx-sender
    (merge member-data {
      loan-balance: (- (get loan-balance member-data) (get amount loan-data))
    })
  )
  
  ;; Add interest to profit pool
  (var-set profit-pool (+ (var-get profit-pool) interest-amount))
  
  (ok true)
  )
)

;; Distribute profits to members (simplified annual distribution)
(define-public (distribute-profits)
  (let (
    (member-data (unwrap! (map-get? members tx-sender) ERR_MEMBER_NOT_FOUND))
    (total-profit (var-get profit-pool))
    (member-share (/ (* total-profit (get deposit-balance member-data)) (var-get total-deposits)))
  )
  (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
  (asserts! (> total-profit u0) ERR_INSUFFICIENT_FUNDS)
  
  ;; Transfer profit share to member
  (try! (as-contract (stx-transfer? member-share tx-sender tx-sender)))
  
  ;; Update profit pool
  (var-set profit-pool (- total-profit member-share))
  
  (ok member-share)
  )
)

;; Track community investment
(define-public (make-community-investment (target principal) (amount uint) (purpose (string-ascii 200)))
  (let (
    (member-data (unwrap! (map-get? members tx-sender) ERR_MEMBER_NOT_FOUND))
  )
  (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
  (asserts! (> amount u0) ERR_INVALID_AMOUNT)
  
  ;; Transfer investment amount
  (try! (as-contract (stx-transfer? amount tx-sender target)))
  
  ;; Record investment
  (map-set investments target {
    amount: amount,
    purpose: purpose,
    date: burn-block-height,
    is-active: true
  })
  
  (ok true)
  )
)


;; title: cooperative-bank
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

