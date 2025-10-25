;; title: art-provenance-certifier
;; version: 1.0.0
;; summary: Issues authentication certificates, manages provenance chain, facilitates trading, tracks ownership history
;; description: A comprehensive smart contract for art authentication and marketplace trading

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-status (err u104))
(define-constant err-not-authenticated (err u105))
(define-constant err-not-for-sale (err u106))
(define-constant err-insufficient-payment (err u107))
(define-constant err-already-authenticated (err u108))

;; Status constants
(define-constant status-pending u0)
(define-constant status-authenticated u1)
(define-constant status-rejected u2)
(define-constant status-for-sale u3)
(define-constant status-sold u4)

;; Data Variables
(define-data-var expert-id-nonce uint u0)
(define-data-var artwork-id-nonce uint u0)
(define-data-var certificate-id-nonce uint u0)
(define-data-var listing-id-nonce uint u0)
(define-data-var total-experts uint u0)
(define-data-var total-artworks uint u0)
(define-data-var total-trades uint u0)
(define-data-var total-trade-volume uint u0)

;; Data Maps

;; Expert registry
(define-map experts
  { expert-id: uint }
  {
    wallet: principal,
    name: (string-ascii 100),
    specialty: (string-ascii 50),
    credentials: (string-ascii 100),
    total-authentications: uint,
    reputation-score: uint,
    active: bool,
    registered-at: uint
  }
)

(define-map expert-wallet-to-id
  { wallet: principal }
  { expert-id: uint }
)

;; Artwork registry
(define-map artworks
  { artwork-id: uint }
  {
    title: (string-ascii 100),
    artist: (string-ascii 100),
    creation-year: uint,
    medium: (string-ascii 50),
    current-owner: principal,
    status: uint,
    authentication-count: uint,
    current-value: uint,
    listed-price: uint,
    registered-at: uint
  }
)

;; Authentication certificates
(define-map certificates
  { certificate-id: uint }
  {
    artwork-id: uint,
    expert-id: uint,
    certificate-hash: (buff 32),
    authentication-notes: (string-ascii 200),
    estimated-value: uint,
    is-authentic: bool,
    issued-at: uint
  }
)

;; Provenance chain
(define-map provenance
  { artwork-id: uint, sequence: uint }
  {
    previous-owner: principal,
    new-owner: principal,
    transfer-price: uint,
    transfer-date: uint,
    certificate-id: (optional uint)
  }
)

;; Marketplace listings
(define-map listings
  { listing-id: uint }
  {
    artwork-id: uint,
    seller: principal,
    price: uint,
    listed-at: uint,
    active: bool
  }
)

;; Ownership tracking
(define-map artwork-ownership
  { artwork-id: uint }
  {
    owner: principal,
    acquired-at: uint,
    acquisition-price: uint,
    provenance-count: uint
  }
)

;; Public Functions

;; Register as an authentication expert
(define-public (register-expert (name (string-ascii 100)) (specialty (string-ascii 50)) (credentials (string-ascii 100)))
  (let
    (
      (new-expert-id (+ (var-get expert-id-nonce) u1))
      (caller tx-sender)
    )
    (asserts! (is-none (map-get? expert-wallet-to-id { wallet: caller })) err-already-exists)
    
    (map-set experts
      { expert-id: new-expert-id }
      {
        wallet: caller,
        name: name,
        specialty: specialty,
        credentials: credentials,
        total-authentications: u0,
        reputation-score: u50,
        active: false,
        registered-at: stacks-block-height
      }
    )
    
    (map-set expert-wallet-to-id
      { wallet: caller }
      { expert-id: new-expert-id }
    )
    
    (var-set expert-id-nonce new-expert-id)
    (var-set total-experts (+ (var-get total-experts) u1))
    
    (ok new-expert-id)
  )
)

;; Activate expert (owner only)
(define-public (activate-expert (expert-id uint))
  (let
    (
      (expert-data (unwrap! (map-get? experts { expert-id: expert-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set experts
      { expert-id: expert-id }
      (merge expert-data { active: true })
    )
    
    (ok true)
  )
)

;; Register artwork
(define-public (register-artwork (title (string-ascii 100)) (artist (string-ascii 100)) (creation-year uint) (medium (string-ascii 50)))
  (let
    (
      (new-artwork-id (+ (var-get artwork-id-nonce) u1))
      (caller tx-sender)
    )
    (map-set artworks
      { artwork-id: new-artwork-id }
      {
        title: title,
        artist: artist,
        creation-year: creation-year,
        medium: medium,
        current-owner: caller,
        status: status-pending,
        authentication-count: u0,
        current-value: u0,
        listed-price: u0,
        registered-at: stacks-block-height
      }
    )
    
    (map-set artwork-ownership
      { artwork-id: new-artwork-id }
      {
        owner: caller,
        acquired-at: stacks-block-height,
        acquisition-price: u0,
        provenance-count: u0
      }
    )
    
    (var-set artwork-id-nonce new-artwork-id)
    (var-set total-artworks (+ (var-get total-artworks) u1))
    
    (ok new-artwork-id)
  )
)

;; Issue authentication certificate
(define-public (issue-certificate (artwork-id uint) (certificate-hash (buff 32)) (authentication-notes (string-ascii 200)) (estimated-value uint) (is-authentic bool))
  (let
    (
      (new-certificate-id (+ (var-get certificate-id-nonce) u1))
      (expert-mapping (unwrap! (map-get? expert-wallet-to-id { wallet: tx-sender }) err-unauthorized))
      (expert-id (get expert-id expert-mapping))
      (expert-data (unwrap! (map-get? experts { expert-id: expert-id }) err-not-found))
      (artwork-data (unwrap! (map-get? artworks { artwork-id: artwork-id }) err-not-found))
    )
    (asserts! (get active expert-data) err-unauthorized)
    
    (map-set certificates
      { certificate-id: new-certificate-id }
      {
        artwork-id: artwork-id,
        expert-id: expert-id,
        certificate-hash: certificate-hash,
        authentication-notes: authentication-notes,
        estimated-value: estimated-value,
        is-authentic: is-authentic,
        issued-at: stacks-block-height
      }
    )
    
    (map-set artworks
      { artwork-id: artwork-id }
      (merge artwork-data {
        status: (if is-authentic status-authenticated status-rejected),
        authentication-count: (+ (get authentication-count artwork-data) u1),
        current-value: estimated-value
      })
    )
    
    (map-set experts
      { expert-id: expert-id }
      (merge expert-data {
        total-authentications: (+ (get total-authentications expert-data) u1)
      })
    )
    
    (var-set certificate-id-nonce new-certificate-id)
    
    (ok new-certificate-id)
  )
)

;; List artwork for sale
(define-public (list-artwork (artwork-id uint) (price uint))
  (let
    (
      (new-listing-id (+ (var-get listing-id-nonce) u1))
      (artwork-data (unwrap! (map-get? artworks { artwork-id: artwork-id }) err-not-found))
      (ownership-data (unwrap! (map-get? artwork-ownership { artwork-id: artwork-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get owner ownership-data)) err-unauthorized)
    (asserts! (is-eq (get status artwork-data) status-authenticated) err-not-authenticated)
    
    (map-set listings
      { listing-id: new-listing-id }
      {
        artwork-id: artwork-id,
        seller: tx-sender,
        price: price,
        listed-at: stacks-block-height,
        active: true
      }
    )
    
    (map-set artworks
      { artwork-id: artwork-id }
      (merge artwork-data {
        status: status-for-sale,
        listed-price: price
      })
    )
    
    (var-set listing-id-nonce new-listing-id)
    
    (ok new-listing-id)
  )
)

;; Purchase artwork
(define-public (purchase-artwork (listing-id uint))
  (let
    (
      (listing-data (unwrap! (map-get? listings { listing-id: listing-id }) err-not-found))
      (artwork-id (get artwork-id listing-data))
      (artwork-data (unwrap! (map-get? artworks { artwork-id: artwork-id }) err-not-found))
      (ownership-data (unwrap! (map-get? artwork-ownership { artwork-id: artwork-id }) err-not-found))
      (seller (get seller listing-data))
      (price (get price listing-data))
      (buyer tx-sender)
      (provenance-count (get provenance-count ownership-data))
    )
    (asserts! (get active listing-data) err-not-for-sale)
    (asserts! (not (is-eq buyer seller)) err-unauthorized)
    
    ;; Record provenance
    (map-set provenance
      { artwork-id: artwork-id, sequence: (+ provenance-count u1) }
      {
        previous-owner: seller,
        new-owner: buyer,
        transfer-price: price,
        transfer-date: stacks-block-height,
        certificate-id: none
      }
    )
    
    ;; Update ownership
    (map-set artwork-ownership
      { artwork-id: artwork-id }
      {
        owner: buyer,
        acquired-at: stacks-block-height,
        acquisition-price: price,
        provenance-count: (+ provenance-count u1)
      }
    )
    
    ;; Update artwork
    (map-set artworks
      { artwork-id: artwork-id }
      (merge artwork-data {
        current-owner: buyer,
        status: status-sold,
        listed-price: u0
      })
    )
    
    ;; Deactivate listing
    (map-set listings
      { listing-id: listing-id }
      (merge listing-data { active: false })
    )
    
    (var-set total-trades (+ (var-get total-trades) u1))
    (var-set total-trade-volume (+ (var-get total-trade-volume) price))
    
    (ok true)
  )
)

;; Cancel listing
(define-public (cancel-listing (listing-id uint))
  (let
    (
      (listing-data (unwrap! (map-get? listings { listing-id: listing-id }) err-not-found))
      (artwork-id (get artwork-id listing-data))
      (artwork-data (unwrap! (map-get? artworks { artwork-id: artwork-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get seller listing-data)) err-unauthorized)
    (asserts! (get active listing-data) err-invalid-status)
    
    (map-set listings
      { listing-id: listing-id }
      (merge listing-data { active: false })
    )
    
    (map-set artworks
      { artwork-id: artwork-id }
      (merge artwork-data {
        status: status-authenticated,
        listed-price: u0
      })
    )
    
    (ok true)
  )
)

;; Read-Only Functions

(define-read-only (get-expert (expert-id uint))
  (ok (map-get? experts { expert-id: expert-id }))
)

(define-read-only (get-expert-by-wallet (wallet principal))
  (match (map-get? expert-wallet-to-id { wallet: wallet })
    mapping (ok (map-get? experts { expert-id: (get expert-id mapping) }))
    (ok none)
  )
)

(define-read-only (get-artwork (artwork-id uint))
  (ok (map-get? artworks { artwork-id: artwork-id }))
)

(define-read-only (get-certificate (certificate-id uint))
  (ok (map-get? certificates { certificate-id: certificate-id }))
)

(define-read-only (get-listing (listing-id uint))
  (ok (map-get? listings { listing-id: listing-id }))
)

(define-read-only (get-ownership (artwork-id uint))
  (ok (map-get? artwork-ownership { artwork-id: artwork-id }))
)

(define-read-only (get-provenance (artwork-id uint) (sequence uint))
  (ok (map-get? provenance { artwork-id: artwork-id, sequence: sequence }))
)

(define-read-only (get-system-stats)
  (ok {
    total-experts: (var-get total-experts),
    total-artworks: (var-get total-artworks),
    total-trades: (var-get total-trades),
    total-trade-volume: (var-get total-trade-volume)
  })
)

(define-read-only (get-contract-owner)
  (ok contract-owner)
)

