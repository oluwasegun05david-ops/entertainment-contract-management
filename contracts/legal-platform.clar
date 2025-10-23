;; Entertainment Contract Management Legal Platform

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-status (err u103))

(define-map agreements
  { agreement-id: uint }
  {
    party-a: principal,
    party-b: principal,
    agreement-type: (string-ascii 50),
    contract-terms: (string-ascii 500),
    start-date: uint,
    end-date: uint,
    status: (string-ascii 20)
  }
)

(define-map negotiation-support
  { negotiation-id: uint }
  {
    agreement-id: uint,
    proposed-terms: (string-ascii 300),
    counter-offer: (string-ascii 300),
    negotiation-status: (string-ascii 20),
    proposed-by: principal,
    timestamp: uint
  }
)

(define-map rights-tracking
  { rights-id: uint }
  {
    agreement-id: uint,
    rights-type: (string-ascii 100),
    territory: (string-ascii 100),
    duration: uint,
    exclusivity: bool,
    holder: principal
  }
)

(define-map renewal-management
  { renewal-id: uint }
  {
    agreement-id: uint,
    renewal-date: uint,
    renewal-terms: (string-ascii 300),
    renewal-status: (string-ascii 20),
    initiated-by: principal
  }
)

(define-data-var agreement-nonce uint u0)
(define-data-var negotiation-nonce uint u0)
(define-data-var rights-nonce uint u0)
(define-data-var renewal-nonce uint u0)

(define-public (draft-agreement (party-b principal) (agreement-type (string-ascii 50)) (contract-terms (string-ascii 500)) (start-date uint) (end-date uint))
  (let
    (
      (agreement-id (+ (var-get agreement-nonce) u1))
    )
    (map-set agreements
      { agreement-id: agreement-id }
      {
        party-a: tx-sender,
        party-b: party-b,
        agreement-type: agreement-type,
        contract-terms: contract-terms,
        start-date: start-date,
        end-date: end-date,
        status: "draft"
      }
    )
    (var-set agreement-nonce agreement-id)
    (ok agreement-id)
  )
)

(define-public (propose-negotiation (agreement-id uint) (proposed-terms (string-ascii 300)))
  (let
    (
      (negotiation-id (+ (var-get negotiation-nonce) u1))
      (agreement (unwrap! (map-get? agreements { agreement-id: agreement-id }) err-not-found))
    )
    (asserts! (or (is-eq tx-sender (get party-a agreement)) (is-eq tx-sender (get party-b agreement))) err-unauthorized)
    (map-set negotiation-support
      { negotiation-id: negotiation-id }
      {
        agreement-id: agreement-id,
        proposed-terms: proposed-terms,
        counter-offer: "",
        negotiation-status: "pending",
        proposed-by: tx-sender,
        timestamp: stacks-block-height
      }
    )
    (var-set negotiation-nonce negotiation-id)
    (ok negotiation-id)
  )
)

(define-public (respond-negotiation (negotiation-id uint) (counter-offer (string-ascii 300)) (new-status (string-ascii 20)))
  (let
    (
      (negotiation (unwrap! (map-get? negotiation-support { negotiation-id: negotiation-id }) err-not-found))
      (agreement (unwrap! (map-get? agreements { agreement-id: (get agreement-id negotiation) }) err-not-found))
    )
    (asserts! (or (is-eq tx-sender (get party-a agreement)) (is-eq tx-sender (get party-b agreement))) err-unauthorized)
    (map-set negotiation-support
      { negotiation-id: negotiation-id }
      (merge negotiation { counter-offer: counter-offer, negotiation-status: new-status })
    )
    (ok true)
  )
)

(define-public (register-rights (agreement-id uint) (rights-type (string-ascii 100)) (territory (string-ascii 100)) (duration uint) (exclusivity bool) (holder principal))
  (let
    (
      (rights-id (+ (var-get rights-nonce) u1))
      (agreement (unwrap! (map-get? agreements { agreement-id: agreement-id }) err-not-found))
    )
    (asserts! (or (is-eq tx-sender (get party-a agreement)) (is-eq tx-sender (get party-b agreement))) err-unauthorized)
    (map-set rights-tracking
      { rights-id: rights-id }
      {
        agreement-id: agreement-id,
        rights-type: rights-type,
        territory: territory,
        duration: duration,
        exclusivity: exclusivity,
        holder: holder
      }
    )
    (var-set rights-nonce rights-id)
    (ok rights-id)
  )
)

(define-public (initiate-renewal (agreement-id uint) (renewal-date uint) (renewal-terms (string-ascii 300)))
  (let
    (
      (renewal-id (+ (var-get renewal-nonce) u1))
      (agreement (unwrap! (map-get? agreements { agreement-id: agreement-id }) err-not-found))
    )
    (asserts! (or (is-eq tx-sender (get party-a agreement)) (is-eq tx-sender (get party-b agreement))) err-unauthorized)
    (map-set renewal-management
      { renewal-id: renewal-id }
      {
        agreement-id: agreement-id,
        renewal-date: renewal-date,
        renewal-terms: renewal-terms,
        renewal-status: "pending",
        initiated-by: tx-sender
      }
    )
    (var-set renewal-nonce renewal-id)
    (ok renewal-id)
  )
)

(define-public (update-agreement-status (agreement-id uint) (new-status (string-ascii 20)))
  (let
    (
      (agreement (unwrap! (map-get? agreements { agreement-id: agreement-id }) err-not-found))
    )
    (asserts! (or (is-eq tx-sender (get party-a agreement)) (is-eq tx-sender (get party-b agreement))) err-unauthorized)
    (map-set agreements
      { agreement-id: agreement-id }
      (merge agreement { status: new-status })
    )
    (ok true)
  )
)

(define-public (update-renewal-status (renewal-id uint) (new-status (string-ascii 20)))
  (let
    (
      (renewal (unwrap! (map-get? renewal-management { renewal-id: renewal-id }) err-not-found))
      (agreement (unwrap! (map-get? agreements { agreement-id: (get agreement-id renewal) }) err-not-found))
    )
    (asserts! (or (is-eq tx-sender (get party-a agreement)) (is-eq tx-sender (get party-b agreement))) err-unauthorized)
    (map-set renewal-management
      { renewal-id: renewal-id }
      (merge renewal { renewal-status: new-status })
    )
    (ok true)
  )
)

(define-read-only (get-agreement (agreement-id uint))
  (map-get? agreements { agreement-id: agreement-id })
)

(define-read-only (get-negotiation (negotiation-id uint))
  (map-get? negotiation-support { negotiation-id: negotiation-id })
)

(define-read-only (get-rights (rights-id uint))
  (map-get? rights-tracking { rights-id: rights-id })
)

(define-read-only (get-renewal (renewal-id uint))
  (map-get? renewal-management { renewal-id: renewal-id })
)


;; title: legal-platform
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

