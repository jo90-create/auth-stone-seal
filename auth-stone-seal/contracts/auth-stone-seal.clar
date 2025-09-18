;; AuthStone Seal - Zero-Knowledge Identity Verification System
;; A smart contract for managing digital badges and reputation

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-insufficient-stake (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-invalid-badge (err u105))

;; Minimum stake required for badge issuers
(define-constant min-issuer-stake u1000000) ;; 1 STX in microSTX

;; Data Variables
(define-data-var next-badge-id uint u1)
(define-data-var next-issuer-id uint u1)

;; Data Maps

;; Identity Stones - Master identity anchors
(define-map identity-stones
  { user: principal }
  {
    stone-hash: (buff 32),
    created-at: uint,
    reputation-score: uint,
    is-active: bool
  }
)

;; Badge Issuers - Entities that can issue badges
(define-map badge-issuers
  { issuer-id: uint }
  {
    issuer: principal,
    name: (string-ascii 50),
    stake-amount: uint,
    total-badges-issued: uint,
    reputation: uint,
    is-verified: bool
  }
)

;; Digital Badges - Cryptographic seals for achievements
(define-map digital-badges
  { badge-id: uint }
  {
    issuer-id: uint,
    recipient: principal,
    badge-type: (string-ascii 30),
    skill-domain: (string-ascii 30),
    zk-proof-hash: (buff 32),
    weight: uint,
    issued-at: uint,
    expires-at: (optional uint),
    is-revoked: bool
  }
)

;; User Badge Collections
(define-map user-badges
  { user: principal, badge-id: uint }
  { is-owned: bool }
)

;; Domain Reputation Aggregates
(define-map domain-reputation
  { user: principal, domain: (string-ascii 30) }
  {
    total-weight: uint,
    badge-count: uint,
    last-updated: uint
  }
)

;; Issuer Principal to ID mapping
(define-map issuer-principal-to-id
  { issuer: principal }
  { issuer-id: uint }
)

;; Public Functions

;; Initialize Identity Stone
(define-public (create-identity-stone (stone-hash (buff 32)))
  (let ((user tx-sender))
    (if (is-none (map-get? identity-stones { user: user }))
      (begin
        (map-set identity-stones
          { user: user }
          {
            stone-hash: stone-hash,
            created-at: block-height,
            reputation-score: u0,
            is-active: true
          }
        )
        (ok true)
      )
      err-already-exists
    )
  )
)

;; Register Badge Issuer
(define-public (register-issuer (name (string-ascii 50)))
  (let (
    (issuer tx-sender)
    (issuer-id (var-get next-issuer-id))
  )
    (if (>= (stx-get-balance issuer) min-issuer-stake)
      (begin
        ;; Transfer stake to contract
        (try! (stx-transfer? min-issuer-stake issuer (as-contract tx-sender)))
        
        ;; Register issuer
        (map-set badge-issuers
          { issuer-id: issuer-id }
          {
            issuer: issuer,
            name: name,
            stake-amount: min-issuer-stake,
            total-badges-issued: u0,
            reputation: u100, ;; Starting reputation
            is-verified: false
          }
        )
        
        ;; Map principal to ID
        (map-set issuer-principal-to-id
          { issuer: issuer }
          { issuer-id: issuer-id }
        )
        
        ;; Increment issuer ID
        (var-set next-issuer-id (+ issuer-id u1))
        (ok issuer-id)
      )
      err-insufficient-stake
    )
  )
)

;; Issue Digital Badge
(define-public (issue-badge 
  (recipient principal)
  (badge-type (string-ascii 30))
  (skill-domain (string-ascii 30))
  (zk-proof-hash (buff 32))
  (weight uint)
  (expires-at (optional uint))
)
  (let (
    (issuer tx-sender)
    (badge-id (var-get next-badge-id))
    (issuer-data (unwrap! (get issuer-id (map-get? issuer-principal-to-id { issuer: issuer })) err-unauthorized))
  )
    ;; Verify issuer exists and recipient has identity stone
    (asserts! (is-some (map-get? badge-issuers { issuer-id: issuer-data })) err-unauthorized)
    (asserts! (is-some (map-get? identity-stones { user: recipient })) err-not-found)
    
    ;; Issue badge
    (map-set digital-badges
      { badge-id: badge-id }
      {
        issuer-id: issuer-data,
        recipient: recipient,
        badge-type: badge-type,
        skill-domain: skill-domain,
        zk-proof-hash: zk-proof-hash,
        weight: weight,
        issued-at: block-height,
        expires-at: expires-at,
        is-revoked: false
      }
    )
    
    ;; Add to user's badge collection
    (map-set user-badges
      { user: recipient, badge-id: badge-id }
      { is-owned: true }
    )
    
    ;; Update domain reputation
    (update-domain-reputation recipient skill-domain weight)
    
    ;; Update issuer stats
    (update-issuer-stats issuer-data)
    
    ;; Update user's overall reputation
    (update-user-reputation recipient weight)
    
    ;; Increment badge ID
    (var-set next-badge-id (+ badge-id u1))
    (ok badge-id)
  )
)

;; Verify Badge
(define-read-only (verify-badge (badge-id uint))
  (let ((badge (map-get? digital-badges { badge-id: badge-id })))
    (if (is-some badge)
      (let ((badge-data (unwrap-panic badge)))
        (ok {
          is-valid: (and 
            (not (get is-revoked badge-data))
            (or 
              (is-none (get expires-at badge-data))
              (< block-height (unwrap-panic (get expires-at badge-data)))
            )
          ),
          badge-type: (get badge-type badge-data),
          skill-domain: (get skill-domain badge-data),
          weight: (get weight badge-data),
          issued-at: (get issued-at badge-data)
        })
      )
      err-not-found
    )
  )
)

;; Get User's Domain Reputation
(define-read-only (get-domain-reputation (user principal) (domain (string-ascii 30)))
  (map-get? domain-reputation { user: user, domain: domain })
)

;; Get User's Overall Reputation
(define-read-only (get-user-reputation (user principal))
  (let ((stone (map-get? identity-stones { user: user })))
    (if (is-some stone)
      (ok (get reputation-score (unwrap-panic stone)))
      err-not-found
    )
  )
)

;; Get Badge Details
(define-read-only (get-badge (badge-id uint))
  (map-get? digital-badges { badge-id: badge-id })
)

;; Get Issuer Details
(define-read-only (get-issuer (issuer-id uint))
  (map-get? badge-issuers { issuer-id: issuer-id })
)

;; Check if user owns a badge
(define-read-only (user-owns-badge (user principal) (badge-id uint))
  (default-to false (get is-owned (map-get? user-badges { user: user, badge-id: badge-id })))
)

;; Private Functions

;; Update Domain Reputation
(define-private (update-domain-reputation (user principal) (domain (string-ascii 30)) (weight uint))
  (let (
    (current-rep (default-to { total-weight: u0, badge-count: u0, last-updated: u0 }
      (map-get? domain-reputation { user: user, domain: domain })))
  )
    (map-set domain-reputation
      { user: user, domain: domain }
      {
        total-weight: (+ (get total-weight current-rep) weight),
        badge-count: (+ (get badge-count current-rep) u1),
        last-updated: block-height
      }
    )
  )
)

;; Update Issuer Statistics
(define-private (update-issuer-stats (issuer-id uint))
  (let ((issuer-data (unwrap-panic (map-get? badge-issuers { issuer-id: issuer-id }))))
    (map-set badge-issuers
      { issuer-id: issuer-id }
      (merge issuer-data { total-badges-issued: (+ (get total-badges-issued issuer-data) u1) })
    )
  )
)

;; Update User Reputation
(define-private (update-user-reputation (user principal) (weight uint))
  (let ((stone-data (unwrap-panic (map-get? identity-stones { user: user }))))
    (map-set identity-stones
      { user: user }
      (merge stone-data { reputation-score: (+ (get reputation-score stone-data) weight) })
    )
  )
)

;; Owner Functions

;; Verify Issuer (Admin function)
(define-public (verify-issuer (issuer-id uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (let ((issuer-data (unwrap! (map-get? badge-issuers { issuer-id: issuer-id }) err-not-found)))
      (map-set badge-issuers
        { issuer-id: issuer-id }
        (merge issuer-data { is-verified: true })
      )
      (ok true)
    )
  )
)

;; Revoke Badge (Admin or Issuer function)
(define-public (revoke-badge (badge-id uint))
  (let (
    (badge-data (unwrap! (map-get? digital-badges { badge-id: badge-id }) err-not-found))
    (issuer-data (unwrap! (map-get? badge-issuers { issuer-id: (get issuer-id badge-data) }) err-not-found))
  )
    ;; Only contract owner or badge issuer can revoke
    (asserts! (or 
      (is-eq tx-sender contract-owner)
      (is-eq tx-sender (get issuer issuer-data))
    ) err-unauthorized)
    
    (map-set digital-badges
      { badge-id: badge-id }
      (merge badge-data { is-revoked: true })
    )
    (ok true)
  )
)