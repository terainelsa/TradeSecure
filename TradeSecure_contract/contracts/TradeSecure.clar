;; title: TradeSecure
;; version: 1.0.0
;; summary: A specialized escrow contract for import/export trade
;; description: Manages tokenized payments secured against bills of lading and customs documentation

;; traits
;;

;; token definitions
;;

;; constants
;;

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ESCROW-NOT-FOUND (err u101))
(define-constant ERR-INVALID-STATUS (err u102))
(define-constant ERR-INSUFFICIENT-FUNDS (err u103))
(define-constant ERR-ALREADY-EXISTS (err u104))
(define-constant ERR-EXPIRED (err u105))
(define-constant ERR-NOT-EXPIRED (err u106))
(define-constant ERR-INVALID-AMOUNT (err u107))
(define-constant ERR-INVALID-PARTY (err u108))
(define-constant ERR-DOCUMENT-NOT-VERIFIED (err u109))

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Escrow status constants
(define-constant STATUS-CREATED u0)
(define-constant STATUS-FUNDED u1)
(define-constant STATUS-BOL-SUBMITTED u2)
(define-constant STATUS-CUSTOMS-VERIFIED u3)
(define-constant STATUS-RELEASED u4)
(define-constant STATUS-DISPUTED u5)
(define-constant STATUS-REFUNDED u6)
(define-constant STATUS-CANCELLED u7)

;; data vars
;;

;; Counter for escrow IDs
(define-data-var escrow-counter uint u0)

;; Fee percentage (in basis points, e.g., 100 = 1%)
(define-data-var platform-fee-bps uint u100)

;; data maps
;;

;; Main escrow data structure
(define-map escrows
  { escrow-id: uint }
  {
    buyer: principal,
    seller: principal,
    amount: uint,
    status: uint,
    created-at: uint,
    expiry-block: uint,
    bol-hash: (optional (buff 32)),
    bol-submitted-at: (optional uint),
    customs-hash: (optional (buff 32)),
    customs-verified-at: (optional uint),
    description: (string-ascii 256),
    released-amount: uint,
    refunded-amount: uint
  }
)

;; Document verification by authorized verifiers
(define-map authorized-verifiers
  { verifier: principal }
  { active: bool }
)

;; Dispute information
(define-map disputes
  { escrow-id: uint }
  {
    initiated-by: principal,
    initiated-at: uint,
    reason: (string-ascii 500),
    resolved: bool,
    resolution: (optional (string-ascii 500))
  }
)

;; Platform fee collection
(define-map collected-fees
  { recipient: principal }
  { amount: uint }
)

;; public functions
;;

;; Initialize an authorized verifier (only contract owner)
(define-public (add-verifier (verifier principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (ok (map-set authorized-verifiers { verifier: verifier } { active: true }))
  )
)

;; Remove a verifier
(define-public (remove-verifier (verifier principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (ok (map-set authorized-verifiers { verifier: verifier } { active: false }))
  )
)

;; Update platform fee
(define-public (update-platform-fee (new-fee-bps uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (ok (var-set platform-fee-bps new-fee-bps))
  )
)

;; Create a new escrow
(define-public (create-escrow
  (seller principal)
  (amount uint)
  (expiry-blocks uint)
  (description (string-ascii 256)))
  (let
    (
      (escrow-id (+ (var-get escrow-counter) u1))
      (expiry-block (+ stacks-block-height expiry-blocks))
    )
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (not (is-eq tx-sender seller)) ERR-INVALID-PARTY)

    (map-set escrows
      { escrow-id: escrow-id }
      {
        buyer: tx-sender,
        seller: seller,
        amount: amount,
        status: STATUS-CREATED,
        created-at: stacks-block-height,
        expiry-block: expiry-block,
        bol-hash: none,
        bol-submitted-at: none,
        customs-hash: none,
        customs-verified-at: none,
        description: description,
        released-amount: u0,
        refunded-amount: u0
      }
    )

    (var-set escrow-counter escrow-id)
    (ok escrow-id)
  )
)

;; Fund an escrow (buyer deposits STX)
(define-public (fund-escrow (escrow-id uint))
  (let
    (
      (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) ERR-ESCROW-NOT-FOUND))
      (amount (get amount escrow))
    )
    (asserts! (is-eq tx-sender (get buyer escrow)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status escrow) STATUS-CREATED) ERR-INVALID-STATUS)
    (asserts! (< stacks-block-height (get expiry-block escrow)) ERR-EXPIRED)

    ;; Transfer STX to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))

    ;; Update escrow status
    (ok (map-set escrows
      { escrow-id: escrow-id }
      (merge escrow { status: STATUS-FUNDED })
    ))
  )
)

;; Submit bill of lading (seller)
(define-public (submit-bol (escrow-id uint) (bol-hash (buff 32)))
  (let
    (
      (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) ERR-ESCROW-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get seller escrow)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status escrow) STATUS-FUNDED) ERR-INVALID-STATUS)
    (asserts! (< stacks-block-height (get expiry-block escrow)) ERR-EXPIRED)

    (ok (map-set escrows
      { escrow-id: escrow-id }
      (merge escrow {
        status: STATUS-BOL-SUBMITTED,
        bol-hash: (some bol-hash),
        bol-submitted-at: (some stacks-block-height)
      })
    ))
  )
)

;; Verify customs documentation (authorized verifier only)
(define-public (verify-customs (escrow-id uint) (customs-hash (buff 32)))
  (let
    (
      (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) ERR-ESCROW-NOT-FOUND))
      (verifier-info (unwrap! (map-get? authorized-verifiers { verifier: tx-sender }) ERR-NOT-AUTHORIZED))
    )
    (asserts! (get active verifier-info) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status escrow) STATUS-BOL-SUBMITTED) ERR-INVALID-STATUS)
    (asserts! (< stacks-block-height (get expiry-block escrow)) ERR-EXPIRED)

    (ok (map-set escrows
      { escrow-id: escrow-id }
      (merge escrow {
        status: STATUS-CUSTOMS-VERIFIED,
        customs-hash: (some customs-hash),
        customs-verified-at: (some stacks-block-height)
      })
    ))
  )
)

;; Release funds to seller (buyer confirms receipt)
(define-public (release-funds (escrow-id uint))
  (let
    (
      (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) ERR-ESCROW-NOT-FOUND))
      (amount (get amount escrow))
      (fee-bps (var-get platform-fee-bps))
      (fee-amount (/ (* amount fee-bps) u10000))
      (seller-amount (- amount fee-amount))
    )
    (asserts! (is-eq tx-sender (get buyer escrow)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status escrow) STATUS-CUSTOMS-VERIFIED) ERR-INVALID-STATUS)

    ;; Transfer funds to seller
    (try! (as-contract (stx-transfer? seller-amount tx-sender (get seller escrow))))

    ;; Collect platform fee
    (try! (as-contract (stx-transfer? fee-amount tx-sender CONTRACT-OWNER)))

    ;; Update escrow status
    (ok (map-set escrows
      { escrow-id: escrow-id }
      (merge escrow {
        status: STATUS-RELEASED,
        released-amount: amount
      })
    ))
  )
)

;; Initiate a dispute
(define-public (initiate-dispute (escrow-id uint) (reason (string-ascii 500)))
  (let
    (
      (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) ERR-ESCROW-NOT-FOUND))
    )
    (asserts!
      (or
        (is-eq tx-sender (get buyer escrow))
        (is-eq tx-sender (get seller escrow))
      )
      ERR-NOT-AUTHORIZED
    )
    (asserts!
      (or
        (is-eq (get status escrow) STATUS-FUNDED)
        (is-eq (get status escrow) STATUS-BOL-SUBMITTED)
        (is-eq (get status escrow) STATUS-CUSTOMS-VERIFIED)
      )
      ERR-INVALID-STATUS
    )

    (map-set disputes
      { escrow-id: escrow-id }
      {
        initiated-by: tx-sender,
        initiated-at: stacks-block-height,
        reason: reason,
        resolved: false,
        resolution: none
      }
    )

    (ok (map-set escrows
      { escrow-id: escrow-id }
      (merge escrow { status: STATUS-DISPUTED })
    ))
  )
)

;; Resolve dispute (contract owner only)
(define-public (resolve-dispute
  (escrow-id uint)
  (refund-to-buyer bool)
  (resolution (string-ascii 500)))
  (let
    (
      (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) ERR-ESCROW-NOT-FOUND))
      (dispute (unwrap! (map-get? disputes { escrow-id: escrow-id }) ERR-ESCROW-NOT-FOUND))
      (amount (get amount escrow))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status escrow) STATUS-DISPUTED) ERR-INVALID-STATUS)

    ;; Update dispute record
    (map-set disputes
      { escrow-id: escrow-id }
      (merge dispute {
        resolved: true,
        resolution: (some resolution)
      })
    )

    ;; Transfer funds based on resolution
    (if refund-to-buyer
      (begin
        (try! (as-contract (stx-transfer? amount tx-sender (get buyer escrow))))
        (ok (map-set escrows
          { escrow-id: escrow-id }
          (merge escrow {
            status: STATUS-REFUNDED,
            refunded-amount: amount
          })
        ))
      )
      (begin
        (let
          (
            (fee-bps (var-get platform-fee-bps))
            (fee-amount (/ (* amount fee-bps) u10000))
            (seller-amount (- amount fee-amount))
          )
          (try! (as-contract (stx-transfer? seller-amount tx-sender (get seller escrow))))
          (try! (as-contract (stx-transfer? fee-amount tx-sender CONTRACT-OWNER)))
          (ok (map-set escrows
            { escrow-id: escrow-id }
            (merge escrow {
              status: STATUS-RELEASED,
              released-amount: amount
            })
          ))
        )
      )
    )
  )
)

;; Cancel escrow before funding (buyer or seller)
(define-public (cancel-escrow (escrow-id uint))
  (let
    (
      (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) ERR-ESCROW-NOT-FOUND))
    )
    (asserts!
      (or
        (is-eq tx-sender (get buyer escrow))
        (is-eq tx-sender (get seller escrow))
      )
      ERR-NOT-AUTHORIZED
    )
    (asserts! (is-eq (get status escrow) STATUS-CREATED) ERR-INVALID-STATUS)

    (ok (map-set escrows
      { escrow-id: escrow-id }
      (merge escrow { status: STATUS-CANCELLED })
    ))
  )
)

;; Refund expired escrow (buyer can claim after expiry if not released)
(define-public (refund-expired (escrow-id uint))
  (let
    (
      (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) ERR-ESCROW-NOT-FOUND))
      (amount (get amount escrow))
    )
    (asserts! (is-eq tx-sender (get buyer escrow)) ERR-NOT-AUTHORIZED)
    (asserts! (>= stacks-block-height (get expiry-block escrow)) ERR-NOT-EXPIRED)
    (asserts!
      (or
        (is-eq (get status escrow) STATUS-FUNDED)
        (is-eq (get status escrow) STATUS-BOL-SUBMITTED)
      )
      ERR-INVALID-STATUS
    )

    ;; Refund to buyer
    (try! (as-contract (stx-transfer? amount tx-sender (get buyer escrow))))

    (ok (map-set escrows
      { escrow-id: escrow-id }
      (merge escrow {
        status: STATUS-REFUNDED,
        refunded-amount: amount
      })
    ))
  )
)

;; read only functions
;;

;; Get escrow details
(define-read-only (get-escrow (escrow-id uint))
  (map-get? escrows { escrow-id: escrow-id })
)

;; Get dispute details
(define-read-only (get-dispute (escrow-id uint))
  (map-get? disputes { escrow-id: escrow-id })
)

;; Check if verifier is authorized
(define-read-only (is-authorized-verifier (verifier principal))
  (match (map-get? authorized-verifiers { verifier: verifier })
    verifier-info (get active verifier-info)
    false
  )
)

;; Get current escrow counter
(define-read-only (get-escrow-counter)
  (var-get escrow-counter)
)

;; Get platform fee in basis points
(define-read-only (get-platform-fee-bps)
  (var-get platform-fee-bps)
)

;; Get escrow status as string
(define-read-only (get-status-string (status uint))
  (if (is-eq status STATUS-CREATED) "CREATED"
  (if (is-eq status STATUS-FUNDED) "FUNDED"
  (if (is-eq status STATUS-BOL-SUBMITTED) "BOL_SUBMITTED"
  (if (is-eq status STATUS-CUSTOMS-VERIFIED) "CUSTOMS_VERIFIED"
  (if (is-eq status STATUS-RELEASED) "RELEASED"
  (if (is-eq status STATUS-DISPUTED) "DISPUTED"
  (if (is-eq status STATUS-REFUNDED) "REFUNDED"
  (if (is-eq status STATUS-CANCELLED) "CANCELLED"
  "UNKNOWN"))))))))
)

;; Check if escrow is expired
(define-read-only (is-escrow-expired (escrow-id uint))
  (match (map-get? escrows { escrow-id: escrow-id })
    escrow (>= stacks-block-height (get expiry-block escrow))
    false
  )
)

;; private functions
;;
