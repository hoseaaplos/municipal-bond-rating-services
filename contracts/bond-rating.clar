;; Municipal Bond Rating Services Contract

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_BOND_NOT_FOUND (err u101))
(define-constant ERR_INVALID_RATING (err u102))
(define-constant ERR_ALREADY_RATED (err u103))

(define-data-var next-bond-id uint u1)

(define-map bonds
  uint
  {
    issuer: principal,
    bond-amount: uint,
    maturity-years: uint,
    purpose: (string-ascii 100),
    financial-strength: uint,
    debt-burden: uint,
    economic-base: uint,
    management-quality: uint,
    rating: (optional (string-ascii 10)),
    rated-by: (optional principal),
    rating-date: (optional uint)
  }
)

(define-map authorized-raters principal bool)

(define-public (add-rater (rater principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (ok (map-set authorized-raters rater true))
  )
)

(define-public (remove-rater (rater principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (ok (map-delete authorized-raters rater))
  )
)

(define-public (submit-bond-for-rating 
  (issuer principal)
  (bond-amount uint)
  (maturity-years uint)
  (purpose (string-ascii 100))
  (financial-strength uint)
  (debt-burden uint)
  (economic-base uint)
  (management-quality uint)
)
  (let ((bond-id (var-get next-bond-id)))
    (map-set bonds bond-id {
      issuer: issuer,
      bond-amount: bond-amount,
      maturity-years: maturity-years,
      purpose: purpose,
      financial-strength: financial-strength,
      debt-burden: debt-burden,
      economic-base: economic-base,
      management-quality: management-quality,
      rating: none,
      rated-by: none,
      rating-date: none
    })
    (var-set next-bond-id (+ bond-id u1))
    (ok bond-id)
  )
)

(define-public (assign-rating (bond-id uint) (rating (string-ascii 10)))
  (let ((bond-data (unwrap! (map-get? bonds bond-id) ERR_BOND_NOT_FOUND)))
    (asserts! (default-to false (map-get? authorized-raters tx-sender)) ERR_NOT_AUTHORIZED)
    (asserts! (is-none (get rating bond-data)) ERR_ALREADY_RATED)
    (asserts! (is-valid-rating rating) ERR_INVALID_RATING)
    (ok (map-set bonds bond-id 
      (merge bond-data {
        rating: (some rating),
        rated-by: (some tx-sender),
        rating-date: (some stacks-block-height)
      })
    ))
  )
)

(define-public (update-bond-analysis 
  (bond-id uint)
  (financial-strength uint)
  (debt-burden uint)
  (economic-base uint)
  (management-quality uint)
)
  (let ((bond-data (unwrap! (map-get? bonds bond-id) ERR_BOND_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get issuer bond-data)) ERR_NOT_AUTHORIZED)
    (asserts! (is-none (get rating bond-data)) ERR_ALREADY_RATED)
    (ok (map-set bonds bond-id 
      (merge bond-data {
        financial-strength: financial-strength,
        debt-burden: debt-burden,
        economic-base: economic-base,
        management-quality: management-quality
      })
    ))
  )
)

(define-read-only (get-bond-info (bond-id uint))
  (map-get? bonds bond-id)
)

(define-read-only (get-bond-rating (bond-id uint))
  (match (map-get? bonds bond-id)
    bond-data (get rating bond-data)
    none
  )
)

(define-read-only (is-authorized-rater (rater principal))
  (default-to false (map-get? authorized-raters rater))
)

(define-read-only (calculate-composite-score 
  (financial-strength uint)
  (debt-burden uint)
  (economic-base uint)
  (management-quality uint)
)
  (/ (+ financial-strength debt-burden economic-base management-quality) u4)
)

(define-private (is-valid-rating (rating (string-ascii 10)))
  (or 
    (is-eq rating "AAA")
    (is-eq rating "AA+")
    (is-eq rating "AA")
    (is-eq rating "AA-")
    (is-eq rating "A+")
    (is-eq rating "A")
    (is-eq rating "A-")
    (is-eq rating "BBB+")
    (is-eq rating "BBB")
    (is-eq rating "BBB-")
    (is-eq rating "BB+")
    (is-eq rating "BB")
    (is-eq rating "BB-")
    (is-eq rating "B+")
    (is-eq rating "B")
    (is-eq rating "B-")
    (is-eq rating "CCC")
    (is-eq rating "CC")
    (is-eq rating "C")
    (is-eq rating "D")
  )
)
