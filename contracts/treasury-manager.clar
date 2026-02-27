;; treasury-manager.clar
;; DAO treasury management - deposits, spending proposals, budgets

;; -----------------------------------------------
;; Constants
;; -----------------------------------------------
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-INSUFFICIENT-FUNDS (err u201))
(define-constant ERR-PROPOSAL-NOT-FOUND (err u202))
(define-constant ERR-ALREADY-APPROVED (err u203))
(define-constant ERR-NOT-ENOUGH-APPROVALS (err u204))
(define-constant ERR-ALREADY-EXECUTED (err u205))
(define-constant ERR-INVALID-AMOUNT (err u206))
(define-constant ERR-INVALID-CATEGORY (err u207))

(define-constant MULTI-SIG-THRESHOLD u3)
(define-constant LARGE-WITHDRAWAL-LIMIT u1000000)

;; -----------------------------------------------
;; Data Variables
;; -----------------------------------------------
(define-data-var treasury-balance uint u0)
(define-data-var total-deposited uint u0)
(define-data-var total-withdrawn uint u0)
(define-data-var spending-nonce uint u0)
(define-data-var admin-count uint u1)

;; -----------------------------------------------
;; Data Maps
;; -----------------------------------------------
(define-map spending-proposals
  uint
  {
    proposer: principal,
    recipient: principal,
    amount: uint,
    category: (string-ascii 32),
    description: (string-ascii 128),
    approvals: uint,
    executed: bool,
    created-at: uint
  }
)

(define-map proposal-approvers
  { proposal-id: uint, approver: principal }
  bool
)

(define-map budget-allocations
  (string-ascii 32)
  {
    allocated: uint,
    spent: uint
  }
)

(define-map treasury-admins
  principal
  bool
)

;; -----------------------------------------------
;; Initialize
;; -----------------------------------------------
(map-set treasury-admins CONTRACT-OWNER true)

;; -----------------------------------------------
;; Private Functions
;; -----------------------------------------------
(define-private (is-treasury-admin (caller principal))
  (default-to false (map-get? treasury-admins caller))
)

;; -----------------------------------------------
;; Public Functions
;; -----------------------------------------------

;; Add a treasury admin
(define-public (add-admin (new-admin principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (map-set treasury-admins new-admin true)
    (var-set admin-count (+ (var-get admin-count) u1))
    (ok true)
  )
)

;; Deposit STX into treasury
(define-public (deposit (amount uint))
  (begin
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (var-set treasury-balance (+ (var-get treasury-balance) amount))
    (var-set total-deposited (+ (var-get total-deposited) amount))
    (ok amount)
  )
)

;; Create a spending proposal
(define-public (create-spending-proposal
    (recipient principal)
    (amount uint)
    (category (string-ascii 32))
    (description (string-ascii 128)))
  (let ((proposal-id (var-get spending-nonce)))
    (asserts! (is-treasury-admin tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (<= amount (var-get treasury-balance)) ERR-INSUFFICIENT-FUNDS)
    (map-set spending-proposals proposal-id
      {
        proposer: tx-sender,
        recipient: recipient,
        amount: amount,
        category: category,
        description: description,
        approvals: u1,
        executed: false,
        created-at: block-height
      })
    (map-set proposal-approvers
      { proposal-id: proposal-id, approver: tx-sender } true)
    (var-set spending-nonce (+ proposal-id u1))
    (ok proposal-id)
  )
)

;; Approve a spending proposal (multi-sig)
(define-public (approve-spending (proposal-id uint))
  (let ((proposal (unwrap! (map-get? spending-proposals proposal-id)
                           ERR-PROPOSAL-NOT-FOUND)))
    (asserts! (is-treasury-admin tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (not (get executed proposal)) ERR-ALREADY-EXECUTED)
    (asserts! (is-none (map-get? proposal-approvers
      { proposal-id: proposal-id, approver: tx-sender }))
      ERR-ALREADY-APPROVED)
    (map-set proposal-approvers
      { proposal-id: proposal-id, approver: tx-sender } true)
    (map-set spending-proposals proposal-id
      (merge proposal { approvals: (+ (get approvals proposal) u1) }))
    (ok true)
  )
)

;; Execute a spending proposal
(define-public (execute-spending (proposal-id uint))
  (let ((proposal (unwrap! (map-get? spending-proposals proposal-id)
                           ERR-PROPOSAL-NOT-FOUND)))
    (asserts! (is-treasury-admin tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (not (get executed proposal)) ERR-ALREADY-EXECUTED)
    (asserts! (<= (get amount proposal) (var-get treasury-balance))
              ERR-INSUFFICIENT-FUNDS)
    ;; Large withdrawals need multi-sig
    (if (>= (get amount proposal) LARGE-WITHDRAWAL-LIMIT)
      (asserts! (>= (get approvals proposal) MULTI-SIG-THRESHOLD)
                ERR-NOT-ENOUGH-APPROVALS)
      true
    )
    (try! (as-contract (stx-transfer?
      (get amount proposal)
      tx-sender
      (get recipient proposal))))
    (var-set treasury-balance
      (- (var-get treasury-balance) (get amount proposal)))
    (var-set total-withdrawn
      (+ (var-get total-withdrawn) (get amount proposal)))
    (map-set spending-proposals proposal-id
      (merge proposal { executed: true }))
    ;; Update budget tracking
    (match (map-get? budget-allocations (get category proposal))
      budget (map-set budget-allocations (get category proposal)
        (merge budget { spent: (+ (get spent budget) (get amount proposal)) }))
      true
    )
    (ok true)
  )
)

;; Set budget allocation for a category
(define-public (set-budget (category (string-ascii 32)) (amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (map-set budget-allocations category
      { allocated: amount, spent: u0 })
    (ok true)
  )
)

;; -----------------------------------------------
;; Read-Only Functions
;; -----------------------------------------------
(define-read-only (get-treasury-stats)
  {
    balance: (var-get treasury-balance),
    total-deposited: (var-get total-deposited),
    total-withdrawn: (var-get total-withdrawn),
    pending-proposals: (var-get spending-nonce)
  }
)

(define-read-only (get-spending-proposal (proposal-id uint))
  (map-get? spending-proposals proposal-id)
)

(define-read-only (get-budget (category (string-ascii 32)))
  (map-get? budget-allocations category)
)

(define-read-only (has-approved (proposal-id uint) (approver principal))
  (default-to false
    (map-get? proposal-approvers
      { proposal-id: proposal-id, approver: approver }))
)

(define-read-only (get-balance)
  (var-get treasury-balance)
)

(define-read-only (is-admin (who principal))
  (is-treasury-admin who)
)
