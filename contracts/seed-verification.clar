
;; title: seed-verification
;; version: 1.0.0
;; summary: Plant genetics tracking system with variety authentication, performance data, and yield prediction
;; description: Smart contract for seed companies and farmers to track seed genetics, verify authenticity, and predict yields

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_SEED_NOT_FOUND (err u101))
(define-constant ERR_INVALID_VARIETY (err u102))
(define-constant ERR_INVALID_DATA (err u103))
(define-constant ERR_ALREADY_EXISTS (err u104))

;; data vars
(define-data-var seed-id-counter uint u0)
(define-data-var variety-counter uint u0)

;; data maps
(define-map seed-registry uint {
  variety-id: uint,
  genetics-hash: (buff 32),
  producer: principal,
  production-date: uint,
  quality-score: uint,
  germination-rate: uint,
  verified: bool,
  yield-prediction: uint
})

(define-map seed-varieties uint {
  name: (string-ascii 50),
  genetics-profile: (buff 32),
  expected-yield: uint,
  maturity-days: uint,
  disease-resistance: uint,
  creator: principal
})

(define-map performance-data uint {
  seed-id: uint,
  actual-yield: uint,
  harvest-date: uint,
  quality-rating: uint,
  farmer: principal,
  weather-conditions: uint
})

(define-map authorized-verifiers principal bool)

;; public functions

;; Register a new seed variety
(define-public (register-variety (name (string-ascii 50)) (genetics-profile (buff 32)) 
                                (expected-yield uint) (maturity-days uint) (disease-resistance uint))
  (let (
    (variety-id (+ (var-get variety-counter) u1))
  )
    (asserts! (> (len name) u0) ERR_INVALID_DATA)
    (asserts! (and (> expected-yield u0) (> maturity-days u0)) ERR_INVALID_DATA)
    (asserts! (<= disease-resistance u100) ERR_INVALID_DATA)
    
    (map-set seed-varieties variety-id {
      name: name,
      genetics-profile: genetics-profile,
      expected-yield: expected-yield,
      maturity-days: maturity-days,
      disease-resistance: disease-resistance,
      creator: tx-sender
    })
    
    (var-set variety-counter variety-id)
    (ok variety-id)
  )
)

;; Register a new seed batch
(define-public (register-seed (variety-id uint) (genetics-hash (buff 32)) 
                             (quality-score uint) (germination-rate uint))
  (let (
    (seed-id (+ (var-get seed-id-counter) u1))
  )
    (asserts! (is-some (map-get? seed-varieties variety-id)) ERR_INVALID_VARIETY)
    (asserts! (and (<= quality-score u100) (<= germination-rate u100)) ERR_INVALID_DATA)
    (asserts! (and (> quality-score u0) (> germination-rate u0)) ERR_INVALID_DATA)
    
    (let (
      (variety-data (unwrap-panic (map-get? seed-varieties variety-id)))
      (yield-prediction (calculate-yield-prediction quality-score germination-rate 
                                                   (get expected-yield variety-data)))
    )
      (map-set seed-registry seed-id {
        variety-id: variety-id,
        genetics-hash: genetics-hash,
        producer: tx-sender,
        production-date: stacks-block-height,
        quality-score: quality-score,
        germination-rate: germination-rate,
        verified: false,
        yield-prediction: yield-prediction
      })
      
      (var-set seed-id-counter seed-id)
      (ok seed-id)
    )
  )
)

;; Verify seed authenticity (only authorized verifiers)
(define-public (verify-seed (seed-id uint) (genetics-hash (buff 32)))
  (begin
    (asserts! (default-to false (map-get? authorized-verifiers tx-sender)) ERR_UNAUTHORIZED)
    (match (map-get? seed-registry seed-id)
      seed-data
      (begin
        (asserts! (is-eq (get genetics-hash seed-data) genetics-hash) ERR_INVALID_DATA)
        (map-set seed-registry seed-id (merge seed-data { verified: true }))
        (ok true)
      )
      ERR_SEED_NOT_FOUND
    )
  )
)

;; Record performance data
(define-public (record-performance (seed-id uint) (actual-yield uint) 
                                  (quality-rating uint) (weather-conditions uint))
  (let (
    (performance-id (+ seed-id (* stacks-block-height u1000000)))
  )
    (asserts! (is-some (map-get? seed-registry seed-id)) ERR_SEED_NOT_FOUND)
    (asserts! (and (<= quality-rating u100) (> actual-yield u0)) ERR_INVALID_DATA)
    (asserts! (<= weather-conditions u100) ERR_INVALID_DATA)
    
    (map-set performance-data performance-id {
      seed-id: seed-id,
      actual-yield: actual-yield,
      harvest-date: stacks-block-height,
      quality-rating: quality-rating,
      farmer: tx-sender,
      weather-conditions: weather-conditions
    })
    
    (ok performance-id)
  )
)

;; Authorize verifier (only contract owner)
(define-public (authorize-verifier (verifier principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (map-set authorized-verifiers verifier true)
    (ok true)
  )
)

;; Remove verifier authorization
(define-public (revoke-verifier (verifier principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (map-delete authorized-verifiers verifier)
    (ok true)
  )
)

;; read only functions

;; Get seed information
(define-read-only (get-seed-info (seed-id uint))
  (map-get? seed-registry seed-id)
)

;; Get variety information
(define-read-only (get-variety-info (variety-id uint))
  (map-get? seed-varieties variety-id)
)

;; Get performance data
(define-read-only (get-performance-data (performance-id uint))
  (map-get? performance-data performance-id)
)

;; Check if seed is verified
(define-read-only (is-seed-verified (seed-id uint))
  (match (map-get? seed-registry seed-id)
    seed-data (ok (get verified seed-data))
    ERR_SEED_NOT_FOUND
  )
)

;; Check if principal is authorized verifier
(define-read-only (is-authorized-verifier (verifier principal))
  (default-to false (map-get? authorized-verifiers verifier))
)

;; Get current seed ID counter
(define-read-only (get-seed-counter)
  (var-get seed-id-counter)
)

;; Get current variety counter
(define-read-only (get-variety-counter)
  (var-get variety-counter)
)

;; private functions

;; Calculate yield prediction based on quality metrics
(define-private (calculate-yield-prediction (quality-score uint) (germination-rate uint) (expected-yield uint))
  (let (
    (quality-factor (/ (* quality-score u100) u100))
    (germination-factor (/ (* germination-rate u100) u100))
    (combined-factor (/ (+ quality-factor germination-factor) u2))
  )
    (/ (* expected-yield combined-factor) u100)
  )
)

