;; Synthetic Asset Minter Contract
;; Creates synthetic assets backed by STX collateral

;; Define the synthetic asset token
(define-fungible-token synth-asset)

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-insufficient-collateral (err u200))
(define-constant err-invalid-amount (err u201))
(define-constant err-position-not-found (err u202))
(define-constant err-insufficient-synth-balance (err u203))

;; Collateral ratio (150% = 15000 basis points)
(define-constant min-collateral-ratio u15000)
(define-constant basis-points u10000)

;; Data variables
(define-data-var total-synth-supply uint u0)
(define-data-var total-collateral uint u0)

;; Maps to track user positions
(define-map user-positions principal {
  collateral-amount: uint,
  synth-minted: uint
})

;; Function 1: Mint synthetic assets by depositing STX collateral
(define-public (mint-synth (synth-amount uint))
  (let (
    (required-collateral (* synth-amount min-collateral-ratio))
    (collateral-needed (/ required-collateral basis-points))
    (existing-position (default-to {collateral-amount: u0, synth-minted: u0} 
                                  (map-get? user-positions tx-sender)))
  )
    ;; Validate input
    (asserts! (> synth-amount u0) err-invalid-amount)
    
    ;; Transfer STX collateral to contract
    (try! (stx-transfer? collateral-needed tx-sender (as-contract tx-sender)))
    
    ;; Mint synthetic tokens to user
    (try! (ft-mint? synth-asset synth-amount tx-sender))
    
    ;; Update user position
    (map-set user-positions tx-sender {
      collateral-amount: (+ (get collateral-amount existing-position) collateral-needed),
      synth-minted: (+ (get synth-minted existing-position) synth-amount)
    })
    
    ;; Update global totals
    (var-set total-synth-supply (+ (var-get total-synth-supply) synth-amount))
    (var-set total-collateral (+ (var-get total-collateral) collateral-needed))
    
    (ok {
      synth-minted: synth-amount,
      collateral-deposited: collateral-needed,
      new-position: (map-get? user-positions tx-sender)
    })
  )
)

;; Function 2: Burn synthetic assets to withdraw collateral
(define-public (burn-synth (synth-amount uint))
  (let (
    (user-position (unwrap! (map-get? user-positions tx-sender) err-position-not-found))
    (collateral-amount (get collateral-amount user-position))
    (synth-minted (get synth-minted user-position))
    (collateral-to-return (/ (* synth-amount collateral-amount) synth-minted))
  )
    ;; Validate input and position
    (asserts! (> synth-amount u0) err-invalid-amount)
    (asserts! (>= synth-minted synth-amount) err-insufficient-synth-balance)
    (asserts! (>= (ft-get-balance synth-asset tx-sender) synth-amount) err-insufficient-synth-balance)
    
    ;; Burn synthetic tokens
    (try! (ft-burn? synth-asset synth-amount tx-sender))
    
    ;; Return collateral proportionally
    (try! (as-contract (stx-transfer? collateral-to-return tx-sender tx-sender)))
    
    ;; Update user position
    (map-set user-positions tx-sender {
      collateral-amount: (- collateral-amount collateral-to-return),
      synth-minted: (- synth-minted synth-amount)
    })
    
    ;; Update global totals
    (var-set total-synth-supply (- (var-get total-synth-supply) synth-amount))
    (var-set total-collateral (- (var-get total-collateral) collateral-to-return))
    
    (ok {
      synth-burned: synth-amount,
      collateral-returned: collateral-to-return,
      remaining-position: (map-get? user-positions tx-sender)
    })
  )
)

;; Read-only functions for querying state
(define-read-only (get-user-position (user principal))
  (map-get? user-positions user))

(define-read-only (get-synth-balance (user principal))
  (ft-get-balance synth-asset user))

(define-read-only (get-total-synth-supply)
  (var-get total-synth-supply))

(define-read-only (get-total-collateral)
  (var-get total-collateral))

(define-read-only (get-collateral-ratio)
  min-collateral-ratio)