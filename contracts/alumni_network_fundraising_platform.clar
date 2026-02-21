;; title: alumni_network_fundraising_platform
;; version: 1.0.0
;; summary: Smart contract for Alumni Network Fundraising Platform

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-AMOUNT u400)
(define-constant ERR-CAMPAIGN-CLOSED u403)
(define-constant ERR-INSUFFICIENT-BALANCE u402)

(define-data-var contract-owner principal tx-sender)
(define-data-var next-campaign-id uint u1)
(define-data-var platform-total-raised uint u0)

(define-map campaigns
  { campaign-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 500),
    creator: principal,
    target-amount: uint,
    raised-amount: uint,
    created-at: uint,
    deadline: uint,
    is-active: bool
  }
)

(define-map donations
  { donor: principal, campaign-id: uint }
  { amount: uint, donated-at: uint }
)

(define-map alumni-profiles
  { alumnus: principal }
  {
    name: (string-ascii 100),
    graduation-year: uint,
    total-donated: uint,
    joined-at: uint
  }
)

(define-read-only (get-campaign (campaign-id uint))
  (map-get? campaigns { campaign-id: campaign-id })
)

(define-read-only (get-alumnus-profile (alumnus principal))
  (map-get? alumni-profiles { alumnus: alumnus })
)

(define-read-only (get-total-raised)
  (var-get platform-total-raised)
)

(define-public (create-campaign (title (string-ascii 100)) (description (string-ascii 500)) (target-amount uint) (deadline uint))
  (let
    (
      (campaign-id (var-get next-campaign-id))
      (current-height burn-block-height)
    )
    (if (> target-amount u0)
      (begin
        (map-set campaigns
          { campaign-id: campaign-id }
          {
            title: title,
            description: description,
            creator: tx-sender,
            target-amount: target-amount,
            raised-amount: u0,
            created-at: current-height,
            deadline: deadline,
            is-active: true
          }
        )
        (var-set next-campaign-id (+ campaign-id u1))
        (ok campaign-id)
      )
      (err ERR-INVALID-AMOUNT)
    )
  )
)

(define-public (donate-to-campaign (campaign-id uint) (amount uint))
  (let
    (
      (campaign (map-get? campaigns { campaign-id: campaign-id }))
    )
    (if (is-none campaign)
      (err ERR-NOT-FOUND)
      (if (not (get is-active (unwrap-panic campaign)))
        (err ERR-CAMPAIGN-CLOSED)
        (if (> amount u0)
          (begin
            (map-set donations
              { donor: tx-sender, campaign-id: campaign-id }
              { amount: amount, donated-at: burn-block-height }
            )
            (map-set campaigns
              { campaign-id: campaign-id }
              (merge (unwrap-panic campaign) { raised-amount: (+ (get raised-amount (unwrap-panic campaign)) amount) })
            )
            (var-set platform-total-raised (+ (var-get platform-total-raised) amount))
            (ok true)
          )
          (err ERR-INVALID-AMOUNT)
        )
      )
    )
  )
)

(define-public (register-alumnus (name (string-ascii 100)) (graduation-year uint))
  (let
    (
      (current-height burn-block-height)
    )
    (map-set alumni-profiles
      { alumnus: tx-sender }
      {
        name: name,
        graduation-year: graduation-year,
        total-donated: u0,
        joined-at: current-height
      }
    )
    (ok true)
  )
)

(define-public (close-campaign (campaign-id uint))
  (let
    (
      (campaign (map-get? campaigns { campaign-id: campaign-id }))
    )
    (if (is-none campaign)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get creator (unwrap-panic campaign)) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set campaigns
            { campaign-id: campaign-id }
            (merge (unwrap-panic campaign) { is-active: false })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (withdraw-campaign-funds (campaign-id uint) (amount uint))
  (let
    (
      (campaign (map-get? campaigns { campaign-id: campaign-id }))
    )
    (if (is-none campaign)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get creator (unwrap-panic campaign)) tx-sender))
        (err ERR-UNAUTHORIZED)
        (if (> amount (get raised-amount (unwrap-panic campaign)))
          (err ERR-INSUFFICIENT-BALANCE)
          (begin
            (map-set campaigns
              { campaign-id: campaign-id }
              (merge (unwrap-panic campaign) { raised-amount: (- (get raised-amount (unwrap-panic campaign)) amount) })
            )
            (ok true)
          )
        )
      )
    )
  )
)
