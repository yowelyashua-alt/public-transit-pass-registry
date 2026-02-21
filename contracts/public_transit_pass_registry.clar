;; title: public_transit_pass_registry
;; version: 1.0.0
;; summary: Smart contract for Public Transit Pass Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-PASS u400)
(define-constant ERR-EXPIRED u410)
(define-constant ERR-ALREADY-EXISTS u409)

(define-data-var pass-counter uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map passes
  { pass-id: uint }
  {
    owner: principal,
    pass-type: (string-ascii 20),
    expiration: uint,
    created-at: uint,
    is-active: bool
  }
)

(define-map pass-holders
  { holder: principal }
  { pass-ids: (list 10 uint) }
)

(define-map pass-types
  { type-name: (string-ascii 20) }
  { price: uint, validity-days: uint }
)

(define-read-only (get-pass (pass-id uint))
  (map-get? passes { pass-id: pass-id })
)

(define-read-only (get-holder-passes (holder principal))
  (map-get? pass-holders { holder: holder })
)

(define-read-only (is-pass-valid (pass-id uint))
  (let ((pass (map-get? passes { pass-id: pass-id })))
    (if (is-none pass)
      (err ERR-NOT-FOUND)
      (ok (and
        (get is-active (unwrap-panic pass))
        (< burn-block-height (get expiration (unwrap-panic pass)))
      ))
    )
  )
)

(define-public (register-pass-type (type-name (string-ascii 20)) (price uint) (validity-days uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (map-set pass-types
      { type-name: type-name }
      { price: price, validity-days: validity-days }
    )
    (ok true)
  )
)

(define-public (issue-pass (holder principal) (pass-type (string-ascii 20)))
  (let (
    (pass-id (+ (var-get pass-counter) u1))
    (pass-type-data (map-get? pass-types { type-name: pass-type }))
    (validity (get validity-days (unwrap! pass-type-data (err ERR-INVALID-PASS))))
    (expiration (+ burn-block-height (* validity u144)))
  )
    (begin
      (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
      (map-set passes
        { pass-id: pass-id }
        {
          owner: holder,
          pass-type: pass-type,
          expiration: expiration,
          created-at: burn-block-height,
          is-active: true
        }
      )
      (var-set pass-counter pass-id)
      (ok pass-id)
    )
  )
)

(define-public (revoke-pass (pass-id uint))
  (let ((pass (map-get? passes { pass-id: pass-id })))
    (begin
      (asserts! (is-some pass) (err ERR-NOT-FOUND))
      (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
      (map-set passes
        { pass-id: pass-id }
        (merge (unwrap-panic pass) { is-active: false })
      )
      (ok true)
    )
  )
)

(define-public (renew-pass (pass-id uint) (pass-type (string-ascii 20)))
  (let (
    (pass (map-get? passes { pass-id: pass-id }))
    (pass-type-data (map-get? pass-types { type-name: pass-type }))
    (validity (get validity-days (unwrap! pass-type-data (err ERR-INVALID-PASS))))
    (new-expiration (+ burn-block-height (* validity u144)))
  )
    (begin
      (asserts! (is-some pass) (err ERR-NOT-FOUND))
      (asserts! (is-eq tx-sender (get owner (unwrap-panic pass))) (err ERR-UNAUTHORIZED))
      (map-set passes
        { pass-id: pass-id }
        (merge (unwrap-panic pass) { expiration: new-expiration, is-active: true })
      )
      (ok true)
    )
  )
)

(define-public (transfer-pass (pass-id uint) (new-owner principal))
  (let ((pass (map-get? passes { pass-id: pass-id })))
    (begin
      (asserts! (is-some pass) (err ERR-NOT-FOUND))
      (asserts! (is-eq tx-sender (get owner (unwrap-panic pass))) (err ERR-UNAUTHORIZED))
      (map-set passes
        { pass-id: pass-id }
        (merge (unwrap-panic pass) { owner: new-owner })
      )
      (ok true)
    )
  )
)
