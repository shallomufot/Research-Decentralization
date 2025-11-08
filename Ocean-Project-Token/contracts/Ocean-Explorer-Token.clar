;; Oceanographic Study Token (OST)
;; A fungible token for funding and tracking oceanographic research

;; Define the token
(define-fungible-token oceanographic-study-token)

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-token-owner (err u101))
(define-constant err-insufficient-balance (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-study-not-found (err u104))
(define-constant err-study-already-completed (err u105))
(define-constant err-unauthorized (err u106))
(define-constant err-study-exists (err u107))
(define-constant err-invalid-principal (err u108))
(define-constant err-invalid-study-id (err u109))

;; Data Variables
(define-data-var token-name (string-ascii 32) "Oceanographic Study Token")
(define-data-var token-symbol (string-ascii 10) "OST")
(define-data-var token-decimals uint u6)
(define-data-var token-uri (optional (string-utf8 256)) none)
(define-data-var study-nonce uint u0)

;; Data Maps
(define-map oceanographic-studies
  { study-id: uint }
  {
    researcher: principal,
    title: (string-utf8 256),
    description: (string-utf8 1024),
    funding-required: uint,
    funding-received: uint,
    completed: bool,
    created-at: uint
  }
)

(define-map study-contributors
  { study-id: uint, contributor: principal }
  { amount: uint }
)

(define-map authorized-researchers
  { researcher: principal }
  { authorized: bool }
)

;; Private validation functions
(define-private (is-valid-principal (address principal))
  (not (is-eq address (as-contract tx-sender)))
)

(define-private (is-valid-study-id (study-id uint))
  (and (> study-id u0) (<= study-id (var-get study-nonce)))
)

;; SIP-010 Trait Implementation

(define-read-only (get-name)
  (ok (var-get token-name))
)

(define-read-only (get-symbol)
  (ok (var-get token-symbol))
)

(define-read-only (get-decimals)
  (ok (var-get token-decimals))
)

(define-read-only (get-balance (account principal))
  (ok (ft-get-balance oceanographic-study-token account))
)

(define-read-only (get-total-supply)
  (ok (ft-get-supply oceanographic-study-token))
)

(define-read-only (get-token-uri)
  (ok (var-get token-uri))
)

;; Transfer function
(define-public (transfer (amount uint) (sender principal) (recipient principal) (memo (optional (buff 34))))
  (begin
    (asserts! (is-valid-principal sender) err-invalid-principal)
    (asserts! (is-valid-principal recipient) err-invalid-principal)
    (asserts! (or (is-eq tx-sender sender) (is-eq contract-caller sender)) err-not-token-owner)
    (asserts! (> amount u0) err-invalid-amount)
    (try! (ft-transfer? oceanographic-study-token amount sender recipient))
    (match memo to-print (print to-print) 0x)
    (ok true)
  )
)

;; Mint function (only contract owner)
(define-public (mint (amount uint) (recipient principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-valid-principal recipient) err-invalid-principal)
    (asserts! (> amount u0) err-invalid-amount)
    (try! (ft-mint? oceanographic-study-token amount recipient))
    (ok true)
  )
)

;; Burn function
(define-public (burn (amount uint) (owner principal))
  (begin
    (asserts! (is-valid-principal owner) err-invalid-principal)
    (asserts! (or (is-eq tx-sender owner) (is-eq contract-caller owner)) err-not-token-owner)
    (asserts! (> amount u0) err-invalid-amount)
    (try! (ft-burn? oceanographic-study-token amount owner))
    (ok true)
  )
)

;; Researcher Management Functions

(define-public (authorize-researcher (researcher principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-valid-principal researcher) err-invalid-principal)
    (ok (map-set authorized-researchers { researcher: researcher } { authorized: true }))
  )
)

(define-public (revoke-researcher (researcher principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-valid-principal researcher) err-invalid-principal)
    (ok (map-set authorized-researchers { researcher: researcher } { authorized: false }))
  )
)

(define-read-only (is-authorized-researcher (researcher principal))
  (default-to false (get authorized (map-get? authorized-researchers { researcher: researcher })))
)

;; Oceanographic Study Functions

(define-public (create-study 
  (title (string-utf8 256))
  (description (string-utf8 1024))
  (funding-required uint))
  (let
    (
      (study-id (+ (var-get study-nonce) u1))
      (title-len (len title))
      (desc-len (len description))
    )
    (asserts! (is-authorized-researcher tx-sender) err-unauthorized)
    (asserts! (> funding-required u0) err-invalid-amount)
    (asserts! (> title-len u0) err-invalid-amount)
    (asserts! (> desc-len u0) err-invalid-amount)
    (asserts! (is-none (map-get? oceanographic-studies { study-id: study-id })) err-study-exists)
    
    (map-set oceanographic-studies
      { study-id: study-id }
      {
        researcher: tx-sender,
        title: title,
        description: description,
        funding-required: funding-required,
        funding-received: u0,
        completed: false,
        created-at: stacks-block-height
      }
    )
    (var-set study-nonce study-id)
    (ok study-id)
  )
)

(define-public (fund-study (study-id uint) (amount uint))
  (let
    (
      (study (unwrap! (map-get? oceanographic-studies { study-id: study-id }) err-study-not-found))
      (current-contribution (default-to u0 (get amount (map-get? study-contributors { study-id: study-id, contributor: tx-sender }))))
    )
    (asserts! (is-valid-study-id study-id) err-invalid-study-id)
    (asserts! (not (get completed study)) err-study-already-completed)
    (asserts! (> amount u0) err-invalid-amount)
    
    ;; Transfer tokens from contributor to researcher
    (try! (ft-transfer? oceanographic-study-token amount tx-sender (get researcher study)))
    
    ;; Update study funding
    (map-set oceanographic-studies
      { study-id: study-id }
      (merge study { funding-received: (+ (get funding-received study) amount) })
    )
    
    ;; Track contributor
    (map-set study-contributors
      { study-id: study-id, contributor: tx-sender }
      { amount: (+ current-contribution amount) }
    )
    
    (ok true)
  )
)

(define-public (complete-study (study-id uint))
  (let
    (
      (study (unwrap! (map-get? oceanographic-studies { study-id: study-id }) err-study-not-found))
    )
    (asserts! (is-valid-study-id study-id) err-invalid-study-id)
    (asserts! (is-eq tx-sender (get researcher study)) err-unauthorized)
    (asserts! (not (get completed study)) err-study-already-completed)
    
    (map-set oceanographic-studies
      { study-id: study-id }
      (merge study { completed: true })
    )
    (ok true)
  )
)

;; Read-only functions for studies

(define-read-only (get-study (study-id uint))
  (ok (map-get? oceanographic-studies { study-id: study-id }))
)

(define-read-only (get-study-contribution (study-id uint) (contributor principal))
  (ok (map-get? study-contributors { study-id: study-id, contributor: contributor }))
)

(define-read-only (get-current-study-nonce)
  (ok (var-get study-nonce))
)

(define-read-only (get-contract-owner)
  (ok contract-owner)
)

;; Calculate funding progress percentage (with 2 decimal places)
(define-read-only (get-funding-progress (study-id uint))
  (match (map-get? oceanographic-studies { study-id: study-id })
    study 
      (let
        (
          (received (get funding-received study))
          (required (get funding-required study))
        )
        (if (is-eq required u0)
          (ok u0)
          (ok (/ (* received u10000) required))
        )
      )
    err-study-not-found
  )
)

;; Check if study is fully funded
(define-read-only (is-study-fully-funded (study-id uint))
  (match (map-get? oceanographic-studies { study-id: study-id })
    study 
      (ok (>= (get funding-received study) (get funding-required study)))
    err-study-not-found
  )
)

;; Initialize contract (mint initial supply to contract owner)
(begin
  (try! (ft-mint? oceanographic-study-token u1000000000000 contract-owner))
  (map-set authorized-researchers { researcher: contract-owner } { authorized: true })
)