;; Efficiency Rewards
;; A smart contract for managing energy efficiency rewards and incentives

;; Constants
(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-INSUFFICIENT-BALANCE (err u201))
(define-constant ERR-INVALID-AMOUNT (err u202))
(define-constant ERR-REWARD-NOT-FOUND (err u203))
(define-constant ERR-ALREADY-CLAIMED (err u204))

;; SIP-010 Token Trait (Simplified for rewards)
(define-fungible-token efficiency-token)

;; Data Variables
(define-data-var contract-owner principal tx-sender)
(define-data-var token-name (string-ascii 32) "Efficiency Token")
(define-data-var token-symbol (string-ascii 10) "EFFI")
(define-data-var token-decimals uint u6)
(define-data-var next-reward-id uint u1)
(define-data-var reward-pool uint u1000000) ;; 1M tokens initial pool

;; Data Maps
(define-map reward-programs
  { program-id: uint }
  {
    name: (string-ascii 100),
    description: (string-ascii 500),
    reward-rate: uint, ;; tokens per efficiency point
    min-efficiency: uint,
    is-active: bool,
    created-by: principal,
    created-at: uint
  }
)

(define-map user-rewards
  { user: principal, program-id: uint }
  {
    total-earned: uint,
    total-claimed: uint,
    last-claim: uint,
    efficiency-score: uint
  }
)

(define-map reward-claims
  { claim-id: uint }
  {
    user: principal,
    program-id: uint,
    amount: uint,
    efficiency-score: uint,
    claimed-at: uint,
    building-id: uint
  }
)

;; Authorization checks
(define-private (is-contract-owner)
  (is-eq tx-sender (var-get contract-owner))
)

;; SIP-010 Functions
(define-public (transfer (amount uint) (sender principal) (recipient principal) (memo (optional (buff 34))))
  (begin
    (asserts! (is-eq tx-sender sender) ERR-NOT-AUTHORIZED)
    (ft-transfer? efficiency-token amount sender recipient)
  )
)

(define-read-only (get-name)
  (ok (var-get token-name))
)

(define-read-only (get-symbol)
  (ok (var-get token-symbol))
)

(define-read-only (get-decimals)
  (ok (var-get token-decimals))
)

(define-read-only (get-balance (who principal))
  (ok (ft-get-balance efficiency-token who))
)

(define-read-only (get-total-supply)
  (ok (ft-get-supply efficiency-token))
)

(define-read-only (get-token-uri)
  (ok none)
)

;; Create a new reward program
(define-public (create-reward-program (name (string-ascii 100)) (description (string-ascii 500))
                                    (reward-rate uint) (min-efficiency uint))
  (let ((program-id (var-get next-reward-id)))
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (asserts! (> (len name) u0) ERR-INVALID-AMOUNT)
    (asserts! (> reward-rate u0) ERR-INVALID-AMOUNT)
    (asserts! (<= min-efficiency u100) ERR-INVALID-AMOUNT)
    
    (map-set reward-programs
      { program-id: program-id }
      {
        name: name,
        description: description,
        reward-rate: reward-rate,
        min-efficiency: min-efficiency,
        is-active: true,
        created-by: tx-sender,
        created-at: stacks-block-height
      }
    )
    
    (var-set next-reward-id (+ program-id u1))
    (ok program-id)
  )
)

;; Calculate and award rewards based on efficiency score
(define-public (award-efficiency-rewards (user principal) (program-id uint) 
                                       (efficiency-score uint) (building-id uint))
  (let (
    (program (unwrap! (map-get? reward-programs { program-id: program-id }) ERR-REWARD-NOT-FOUND))
    (current-rewards (default-to 
      { total-earned: u0, total-claimed: u0, last-claim: u0, efficiency-score: u0 }
      (map-get? user-rewards { user: user, program-id: program-id })))
  )
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (asserts! (get is-active program) ERR-REWARD-NOT-FOUND)
    (asserts! (>= efficiency-score (get min-efficiency program)) ERR-INVALID-AMOUNT)
    (asserts! (> efficiency-score u0) ERR-INVALID-AMOUNT)
    
    (let (
      (reward-amount (* efficiency-score (get reward-rate program)))
      (claim-id (var-get next-reward-id))
    )
      ;; Award tokens to user
      (unwrap! (ft-mint? efficiency-token reward-amount user) ERR-INSUFFICIENT-BALANCE)
      
      ;; Update user rewards record
      (map-set user-rewards
        { user: user, program-id: program-id }
        {
          total-earned: (+ (get total-earned current-rewards) reward-amount),
          total-claimed: (get total-claimed current-rewards),
          last-claim: stacks-block-height,
          efficiency-score: efficiency-score
        }
      )
      
      ;; Record the claim
      (map-set reward-claims
        { claim-id: claim-id }
        {
          user: user,
          program-id: program-id,
          amount: reward-amount,
          efficiency-score: efficiency-score,
          claimed-at: stacks-block-height,
          building-id: building-id
        }
      )
      
      (var-set next-reward-id (+ claim-id u1))
      (ok reward-amount)
    )
  )
)

;; Update reward program status
(define-public (toggle-program-status (program-id uint))
  (let ((program (unwrap! (map-get? reward-programs { program-id: program-id }) ERR-REWARD-NOT-FOUND)))
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    
    (map-set reward-programs
      { program-id: program-id }
      (merge program { is-active: (not (get is-active program)) })
    )
    (ok (not (get is-active program)))
  )
)

;; Bonus rewards for exceptional efficiency
(define-public (award-bonus-rewards (user principal) (amount uint) (reason (string-ascii 200)))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (<= amount (var-get reward-pool)) ERR-INSUFFICIENT-BALANCE)
    
    (unwrap! (ft-mint? efficiency-token amount user) ERR-INSUFFICIENT-BALANCE)
    (var-set reward-pool (- (var-get reward-pool) amount))
    (ok amount)
  )
)

;; Get reward program details
(define-read-only (get-reward-program (program-id uint))
  (map-get? reward-programs { program-id: program-id })
)

;; Get user rewards for a specific program
(define-read-only (get-user-rewards (user principal) (program-id uint))
  (map-get? user-rewards { user: user, program-id: program-id })
)

;; Get reward claim details
(define-read-only (get-reward-claim (claim-id uint))
  (map-get? reward-claims { claim-id: claim-id })
)

;; Calculate potential rewards
(define-read-only (calculate-potential-rewards (program-id uint) (efficiency-score uint))
  (let ((program (map-get? reward-programs { program-id: program-id })))
    (match program
      prog (if (and (get is-active prog) (>= efficiency-score (get min-efficiency prog)))
             (ok (* efficiency-score (get reward-rate prog)))
             (ok u0))
      (err ERR-REWARD-NOT-FOUND)
    )
  )
)

;; Get contract statistics
(define-read-only (get-contract-stats)
  {
    total-supply: (ft-get-supply efficiency-token),
    reward-pool: (var-get reward-pool),
    next-program-id: (var-get next-reward-id),
    contract-owner: (var-get contract-owner)
  }
)
