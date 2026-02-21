;; title: digital_advertising_campaign_billing
;; version: 1.0.0
;; summary: Smart contract for Digital Advertising Campaign Billing

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-INVALID-AMOUNT u400)
(define-constant ERR-CAMPAIGN-EXPIRED u410)
(define-constant ERR-INSUFFICIENT-BALANCE u402)

(define-data-var total-campaigns uint u0)
(define-data-var total-revenue uint u0)

(define-map campaigns
  { campaign-id: uint }
  { advertiser: principal, budget: uint, spent: uint, start-block: uint, end-block: uint, active: bool }
)

(define-map campaign-impressions
  { campaign-id: uint }
  { total-impressions: uint, cost-per-impression: uint }
)

(define-map advertiser-balances
  { advertiser: principal }
  { balance: uint }
)

(define-public (create-campaign (campaign-id uint) (budget uint) (duration uint) (cost-per-impression uint))
  (let ((end-block (+ block-height duration)))
    (if (> budget u0)
      (begin
        (map-set campaigns { campaign-id: campaign-id }
          { advertiser: tx-sender, budget: budget, spent: u0, start-block: block-height, end-block: end-block, active: true }
        )
        (map-set campaign-impressions { campaign-id: campaign-id }
          { total-impressions: u0, cost-per-impression: cost-per-impression }
        )
        (var-set total-campaigns (+ (var-get total-campaigns) u1))
        (ok campaign-id)
      )
      (err ERR-INVALID-AMOUNT)
    )
  )
)

(define-public (deposit-funds (amount uint))
  (let ((current-balance (default-to u0 (get balance (map-get? advertiser-balances { advertiser: tx-sender })))))
    (if (> amount u0)
      (begin
        (map-set advertiser-balances { advertiser: tx-sender }
          { balance: (+ current-balance amount) }
        )
        (ok true)
      )
      (err ERR-INVALID-AMOUNT)
    )
  )
)

(define-public (record-impressions (campaign-id uint) (impression-count uint))
  (let ((campaign (map-get? campaigns { campaign-id: campaign-id }))
        (impressions (map-get? campaign-impressions { campaign-id: campaign-id })))
    (if (is-some campaign)
      (let ((camp-data (unwrap-panic campaign))
            (imp-data (unwrap-panic impressions))
            (new-spent (+ (get spent camp-data) (* impression-count (get cost-per-impression imp-data)))))
        (if (and (< block-height (get end-block camp-data)) (<= new-spent (get budget camp-data)))
          (begin
            (map-set campaigns { campaign-id: campaign-id }
              (merge camp-data { spent: new-spent })
            )
            (map-set campaign-impressions { campaign-id: campaign-id }
              (merge imp-data { total-impressions: (+ (get total-impressions imp-data) impression-count) })
            )
            (var-set total-revenue (+ (var-get total-revenue) new-spent))
            (ok new-spent)
          )
          (err ERR-CAMPAIGN-EXPIRED)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (pause-campaign (campaign-id uint))
  (let ((campaign (map-get? campaigns { campaign-id: campaign-id })))
    (if (is-some campaign)
      (let ((camp-data (unwrap-panic campaign)))
        (if (is-eq (get advertiser camp-data) tx-sender)
          (begin
            (map-set campaigns { campaign-id: campaign-id }
              (merge camp-data { active: false })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (withdraw-balance (amount uint))
  (let ((balance (default-to u0 (get balance (map-get? advertiser-balances { advertiser: tx-sender })))))
    (if (>= balance amount)
      (begin
        (map-set advertiser-balances { advertiser: tx-sender }
          { balance: (- balance amount) }
        )
        (ok amount)
      )
      (err ERR-INSUFFICIENT-BALANCE)
    )
  )
)

(define-read-only (get-campaign-info (campaign-id uint))
  (map-get? campaigns { campaign-id: campaign-id })
)

(define-read-only (get-campaign-impressions (campaign-id uint))
  (map-get? campaign-impressions { campaign-id: campaign-id })
)

(define-read-only (get-advertiser-balance (advertiser principal))
  (default-to u0 (get balance (map-get? advertiser-balances { advertiser: advertiser })))
)
