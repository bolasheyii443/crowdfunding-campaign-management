;; title: crowdfunding_campaign_management
;; version: 1.0.0
;; summary: Smart contract for Crowdfunding Campaign Management

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-INVALID-AMOUNT (err u400))
(define-constant ERR-CAMPAIGN-CLOSED (err u402))
(define-constant ERR-GOAL-NOT-MET (err u403))
(define-constant ERR-CAMPAIGN-EXPIRED (err u405))
(define-constant ERR-ALREADY-FUNDED (err u406))

(define-data-var next-campaign-id uint u1)

(define-map campaigns
  { campaign-id: uint }
  {
    creator: principal,
    title: (string-ascii 256),
    description: (string-ascii 1024),
    goal-amount: uint,
    current-amount: uint,
    deadline: uint,
    is-active: bool,
    created-at: uint,
    refund-claimed: bool
  }
)

(define-map campaign-contributors
  { campaign-id: uint, contributor: principal }
  {
    amount: uint,
    contributed-at: uint
  }
)

(define-map campaign-balances
  { campaign-id: uint }
  { total-balance: uint }
)

(define-read-only (get-campaign (campaign-id uint))
  (map-get? campaigns { campaign-id: campaign-id })
)

(define-read-only (get-campaign-balance (campaign-id uint))
  (map-get? campaign-balances { campaign-id: campaign-id })
)

(define-read-only (get-contributor-amount (campaign-id uint) (contributor principal))
  (map-get? campaign-contributors { campaign-id: campaign-id, contributor: contributor })
)

(define-read-only (get-next-campaign-id)
  (var-get next-campaign-id)
)

(define-public (create-campaign
  (title (string-ascii 256))
  (description (string-ascii 1024))
  (goal-amount uint)
  (duration-blocks uint)
)
  (let
    (
      (campaign-id (var-get next-campaign-id))
      (deadline (+ burn-block-height duration-blocks))
    )
    (asserts! (> goal-amount u0) ERR-INVALID-AMOUNT)
    (map-set campaigns
      { campaign-id: campaign-id }
      {
        creator: tx-sender,
        title: title,
        description: description,
        goal-amount: goal-amount,
        current-amount: u0,
        deadline: deadline,
        is-active: true,
        created-at: burn-block-height,
        refund-claimed: false
      }
    )
    (map-set campaign-balances
      { campaign-id: campaign-id }
      { total-balance: u0 }
    )
    (var-set next-campaign-id (+ campaign-id u1))
    (ok campaign-id)
  )
)

(define-public (contribute (campaign-id uint) (amount uint))
  (let
    (
      (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) ERR-NOT-FOUND))
      (current-balance (default-to { total-balance: u0 } (map-get? campaign-balances { campaign-id: campaign-id })))
      (new-balance (+ (get total-balance current-balance) amount))
    )
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (get is-active campaign) ERR-CAMPAIGN-CLOSED)
    (asserts! (< burn-block-height (get deadline campaign)) ERR-CAMPAIGN-EXPIRED)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (map-set campaign-balances
      { campaign-id: campaign-id }
      { total-balance: new-balance }
    )
    (map-set campaigns
      { campaign-id: campaign-id }
      (merge campaign { current-amount: new-balance })
    )
    (map-set campaign-contributors
      { campaign-id: campaign-id, contributor: tx-sender }
      {
        amount: (+ (default-to u0 (get amount (map-get? campaign-contributors { campaign-id: campaign-id, contributor: tx-sender }))) amount),
        contributed-at: burn-block-height
      }
    )
    (ok true)
  )
)

(define-public (close-campaign (campaign-id uint))
  (let
    (
      (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get creator campaign)) ERR-UNAUTHORIZED)
    (asserts! (get is-active campaign) ERR-CAMPAIGN-CLOSED)
    (map-set campaigns
      { campaign-id: campaign-id }
      (merge campaign { is-active: false })
    )
    (ok true)
  )
)

(define-public (claim-funds (campaign-id uint))
  (let
    (
      (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) ERR-NOT-FOUND))
      (balance (unwrap! (map-get? campaign-balances { campaign-id: campaign-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get creator campaign)) ERR-UNAUTHORIZED)
    (asserts! (>= (get current-amount campaign) (get goal-amount campaign)) ERR-GOAL-NOT-MET)
    (asserts! (>= burn-block-height (get deadline campaign)) ERR-CAMPAIGN-EXPIRED)
    (asserts! (not (get refund-claimed campaign)) ERR-ALREADY-FUNDED)
    (try! (as-contract (stx-transfer? (get total-balance balance) tx-sender tx-sender)))
    (map-set campaigns
      { campaign-id: campaign-id }
      (merge campaign { refund-claimed: true })
    )
    (ok true)
  )
)

(define-public (refund-contributor (campaign-id uint))
  (let
    (
      (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) ERR-NOT-FOUND))
      (contribution (unwrap! (map-get? campaign-contributors { campaign-id: campaign-id, contributor: tx-sender }) ERR-NOT-FOUND))
    )
    (asserts! (>= burn-block-height (get deadline campaign)) ERR-CAMPAIGN-EXPIRED)
    (asserts! (< (get current-amount campaign) (get goal-amount campaign)) ERR-GOAL-NOT-MET)
    (try! (as-contract (stx-transfer? (get amount contribution) tx-sender tx-sender)))
    (ok true)
  )
)
