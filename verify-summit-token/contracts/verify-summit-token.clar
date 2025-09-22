;; VerifySummit - Decentralized Professional Certification Platform
;; A simplified Clarity smart contract for credential verification and reputation management

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ALREADY-EXISTS (err u101))
(define-constant ERR-NOT-FOUND (err u102))
(define-constant ERR-INVALID-INPUT (err u103))
(define-constant ERR-INSUFFICIENT-STAKE (err u104))

;; Contract constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant MIN-STAKE-AMOUNT u1000000) ;; 1 STX in microstx

;; Data structures

;; Certification bodies registry
(define-map certification-bodies
  { body-id: uint }
  {
    name: (string-ascii 64),
    issuer: principal,
    stake-amount: uint,
    reputation-score: uint,
    is-active: bool
  }
)

;; Professional credentials
(define-map credentials
  { credential-id: uint }
  {
    holder: principal,
    issuer-body-id: uint,
    merkle-root: (buff 32),
    issue-date: uint,
    expiry-date: uint,
    is-verified: bool,
    verification-count: uint
  }
)

;; Reputation scores for professionals
(define-map professional-reputation
  { professional: principal }
  {
    total-score: uint,
    credential-count: uint,
    verification-count: uint,
    last-updated: uint,
    decay-factor: uint
  }
)

;; RVT (Reputation Velocity Tokens) balances
(define-map rvt-balances
  { holder: principal }
  { balance: uint }
)

;; Verification requests
(define-map verification-requests
  { request-id: uint }
  {
    requester: principal,
    credential-id: uint,
    verifier: principal,
    status: (string-ascii 20),
    timestamp: uint
  }
)

;; Data variables
(define-data-var next-body-id uint u1)
(define-data-var next-credential-id uint u1)
(define-data-var next-request-id uint u1)
(define-data-var total-rvt-supply uint u0)

;; Read-only functions

(define-read-only (get-certification-body (body-id uint))
  (map-get? certification-bodies { body-id: body-id })
)

(define-read-only (get-credential (credential-id uint))
  (map-get? credentials { credential-id: credential-id })
)

(define-read-only (get-professional-reputation (professional principal))
  (map-get? professional-reputation { professional: professional })
)

(define-read-only (get-rvt-balance (holder principal))
  (default-to u0 
    (get balance (map-get? rvt-balances { holder: holder }))
  )
)

(define-read-only (get-verification-request (request-id uint))
  (map-get? verification-requests { request-id: request-id })
)

;; Private functions

(define-private (calculate-reputation-score (credential-count uint) (verification-count uint))
  (+ (* credential-count u100) (* verification-count u50))
)

;; Public functions

;; Register a certification body
(define-public (register-certification-body (name (string-ascii 64)) (stake-amount uint))
  (let (
    (body-id (var-get next-body-id))
  )
    (asserts! (>= stake-amount MIN-STAKE-AMOUNT) ERR-INSUFFICIENT-STAKE)
    (asserts! (> (len name) u0) ERR-INVALID-INPUT)
    
    ;; Transfer stake to contract
    (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))
    
    ;; Register the certification body
    (map-set certification-bodies
      { body-id: body-id }
      {
        name: name,
        issuer: tx-sender,
        stake-amount: stake-amount,
        reputation-score: u1000, ;; Starting reputation
        is-active: true
      }
    )
    
    ;; Increment body ID counter
    (var-set next-body-id (+ body-id u1))
    
    (ok body-id)
  )
)

;; Issue a credential
(define-public (issue-credential 
  (holder principal) 
  (body-id uint) 
  (merkle-root (buff 32)) 
  (expiry-date uint))
  (let (
    (credential-id (var-get next-credential-id))
    (certification-body (unwrap! (get-certification-body body-id) ERR-NOT-FOUND))
    (current-block-height block-height)
  )
    ;; Verify issuer is the registered body
    (asserts! (is-eq tx-sender (get issuer certification-body)) ERR-NOT-AUTHORIZED)
    (asserts! (get is-active certification-body) ERR-NOT-AUTHORIZED)
    (asserts! (> expiry-date current-block-height) ERR-INVALID-INPUT)
    
    ;; Create credential
    (map-set credentials
      { credential-id: credential-id }
      {
        holder: holder,
        issuer-body-id: body-id,
        merkle-root: merkle-root,
        issue-date: current-block-height,
        expiry-date: expiry-date,
        is-verified: true,
        verification-count: u0
      }
    )
    
    ;; Update professional reputation
    (let (
      (current-rep (default-to 
        { total-score: u0, credential-count: u0, verification-count: u0, last-updated: u0, decay-factor: u100 }
        (get-professional-reputation holder)))
      (new-credential-count (+ (get credential-count current-rep) u1))
      (new-score (calculate-reputation-score new-credential-count (get verification-count current-rep)))
    )
      (map-set professional-reputation
        { professional: holder }
        {
          total-score: new-score,
          credential-count: new-credential-count,
          verification-count: (get verification-count current-rep),
          last-updated: current-block-height,
          decay-factor: (get decay-factor current-rep)
        }
      )
    )
    
    ;; Mint RVT tokens to holder
    (let (
      (rvt-reward u100)
      (current-balance (get-rvt-balance holder))
    )
      (map-set rvt-balances
        { holder: holder }
        { balance: (+ current-balance rvt-reward) }
      )
      (var-set total-rvt-supply (+ (var-get total-rvt-supply) rvt-reward))
    )
    
    ;; Increment credential ID counter
    (var-set next-credential-id (+ credential-id u1))
    
    (ok credential-id)
  )
)

;; Request credential verification
(define-public (request-verification (credential-id uint) (verifier principal))
  (let (
    (request-id (var-get next-request-id))
    (credential (unwrap! (get-credential credential-id) ERR-NOT-FOUND))
  )
    (asserts! (> (get expiry-date credential) block-height) ERR-INVALID-INPUT)
    
    (map-set verification-requests
      { request-id: request-id }
      {
        requester: tx-sender,
        credential-id: credential-id,
        verifier: verifier,
        status: "pending",
        timestamp: block-height
      }
    )
    
    (var-set next-request-id (+ request-id u1))
    (ok request-id)
  )
)

;; Verify a credential (by designated verifier)
(define-public (verify-credential (request-id uint) (is-valid bool))
  (let (
    (request (unwrap! (get-verification-request request-id) ERR-NOT-FOUND))
    (credential-id (get credential-id request))
    (credential (unwrap! (get-credential credential-id) ERR-NOT-FOUND))
    (holder (get holder credential))
  )
    (asserts! (is-eq tx-sender (get verifier request)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status request) "pending") ERR-INVALID-INPUT)
    
    ;; Update verification request status
    (map-set verification-requests
      { request-id: request-id }
      (merge request { status: (if is-valid "verified" "rejected") })
    )
    
    ;; If valid, update credential verification count and reputation
    (if is-valid
      (begin
        ;; Update credential verification count
        (map-set credentials
          { credential-id: credential-id }
          (merge credential { verification-count: (+ (get verification-count credential) u1) })
        )
        
        ;; Update holder's reputation verification count
        (let (
          (current-rep (default-to 
            { total-score: u0, credential-count: u0, verification-count: u0, last-updated: u0, decay-factor: u100 }
            (get-professional-reputation holder)))
          (new-verification-count (+ (get verification-count current-rep) u1))
          (new-score (calculate-reputation-score (get credential-count current-rep) new-verification-count))
        )
          (map-set professional-reputation
            { professional: holder }
            {
              total-score: new-score,
              credential-count: (get credential-count current-rep),
              verification-count: new-verification-count,
              last-updated: block-height,
              decay-factor: (get decay-factor current-rep)
            }
          )
        )
        
        ;; Reward verifier with RVT
        (let (
          (verifier-balance (get-rvt-balance (get verifier request)))
          (reward u50)
        )
          (map-set rvt-balances
            { holder: (get verifier request) }
            { balance: (+ verifier-balance reward) }
          )
          (var-set total-rvt-supply (+ (var-get total-rvt-supply) reward))
        )
      )
      true
    )
    
    (ok is-valid)
  )
)

;; Transfer RVT tokens
(define-public (transfer-rvt (amount uint) (recipient principal))
  (let (
    (sender-balance (get-rvt-balance tx-sender))
  )
    (asserts! (>= sender-balance amount) ERR-INSUFFICIENT-STAKE)
    
    ;; Update sender balance
    (map-set rvt-balances
      { holder: tx-sender }
      { balance: (- sender-balance amount) }
    )
    
    ;; Update recipient balance
    (let (
      (recipient-balance (get-rvt-balance recipient))
    )
      (map-set rvt-balances
        { holder: recipient }
        { balance: (+ recipient-balance amount) }
      )
    )
    
    (ok true)
  )
)

;; Deactivate certification body (only owner)
(define-public (deactivate-certification-body (body-id uint))
  (let (
    (certification-body (unwrap! (get-certification-body body-id) ERR-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    
    (map-set certification-bodies
      { body-id: body-id }
      (merge certification-body { is-active: false })
    )
    
    (ok true)
  )
)