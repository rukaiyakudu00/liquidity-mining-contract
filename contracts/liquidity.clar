;; CATALYST YIELD ORCHESTRATOR SMART CONTRACT
;;
;; An advanced liquidity mining protocol that incentivizes liquidity provision through
;; sophisticated reward distribution mechanisms, dynamic yield multipliers, and 
;; time-weighted staking rewards. The system enables automated yield farming with
;; configurable emission schedules and multi-asset reward orchestration.

(define-constant protocol-administrator tx-sender)
(define-fungible-token catalyst-reward-token)

;; Error Constants
(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-INSUFFICIENT-BALANCE (err u101))
(define-constant ERR-INVALID-AMOUNT (err u102))
(define-constant ERR-POOL-NOT-ACTIVE (err u103))
(define-constant ERR-STAKING-LOCKED (err u104))
(define-constant ERR-REWARDS-CALCULATION-FAILED (err u105))

;; Configuration Constants
(define-constant reward-precision u1000000) ;; 6 decimals
(define-constant maximum-multiplier u5000) ;; 50x in basis points
(define-constant minimum-stake-duration u144) ;; ~1 day in blocks
(define-constant base-emission-rate u1000) ;; Base rewards per block

;; Global State Variables
(define-data-var total-staked-liquidity uint u0)
(define-data-var current-emission-rate uint base-emission-rate)
(define-data-var protocol-active bool true)
(define-data-var last-reward-update uint u0)

;; Liquidity Pool Configuration
(define-map liquidity-pools
  { pool-identifier: uint }
  {
    pool-name: (string-ascii 50),
    stake-token-contract: principal,
    reward-multiplier: uint,
    total-pool-stake: uint,
    accumulated-rewards-per-token: uint,
    last-reward-block: uint,
    pool-active: bool
  }
)

;; Participant Staking Records
(define-map participant-stakes
  { participant-address: principal, pool-id: uint }
  {
    staked-amount: uint,
    stake-timestamp: uint,
    accumulated-rewards: uint,
    last-claim-block: uint,
    reward-debt: uint,
    lock-expiry: uint
  }
)

;; Yield Boost Configuration
(define-map yield-multipliers
  { duration-tier: uint }
  {
    minimum-duration: uint,
    multiplier-percentage: uint,
    tier-active: bool
  }
)

;; Input Validation Functions
(define-private (validate-pool-id (pool-id uint))
  (and (> pool-id u0) (<= pool-id u1000))
)

(define-private (validate-amount (amount uint))
  (and (> amount u0) (<= amount u1000000000000))
)

(define-private (validate-multiplier (multiplier uint))
  (and (> multiplier u0) (<= multiplier maximum-multiplier))
)

;; Authorization Functions
(define-private (verify-administrator)
  (is-eq tx-sender protocol-administrator)
)

(define-private (verify-protocol-active)
  (var-get protocol-active)
)

;; Reward Calculation Engine
(define-private (calculate-pending-rewards (participant principal) (pool-id uint))
  (match (map-get? participant-stakes { participant-address: participant, pool-id: pool-id })
    stake-data (match (map-get? liquidity-pools { pool-identifier: pool-id })
      pool-data (let (
        (blocks-elapsed (- block-height (get last-claim-block stake-data)))
        (base-reward (* (get staked-amount stake-data) blocks-elapsed (var-get current-emission-rate)))
        (multiplied-reward (/ (* base-reward (get reward-multiplier pool-data)) u10000))
      )
        (/ multiplied-reward reward-precision)
      )
      u0
    )
    u0
  )
)

(define-private (update-pool-rewards (pool-id uint))
  (match (map-get? liquidity-pools { pool-identifier: pool-id })
    pool-data (let (
      (blocks-elapsed (- block-height (get last-reward-block pool-data)))
      (total-pool-rewards (* blocks-elapsed (var-get current-emission-rate)))
      (rewards-per-token (if (> (get total-pool-stake pool-data) u0)
                           (/ (* total-pool-rewards reward-precision) (get total-pool-stake pool-data))
                           u0))
      (new-accumulated (+ (get accumulated-rewards-per-token pool-data) rewards-per-token))
    )
      (map-set liquidity-pools
        { pool-identifier: pool-id }
        (merge pool-data {
          accumulated-rewards-per-token: new-accumulated,
          last-reward-block: block-height
        })
      )
      true
    )
    false
  )
)

;; Public Read-Only Functions
(define-read-only (get-pool-information (pool-id uint))
  (map-get? liquidity-pools { pool-identifier: pool-id })
)

(define-read-only (get-participant-stake (participant principal) (pool-id uint))
  (map-get? participant-stakes { participant-address: participant, pool-id: pool-id })
)

(define-read-only (get-pending-rewards (participant principal) (pool-id uint))
  (calculate-pending-rewards participant pool-id)
)

(define-read-only (get-total-staked-liquidity)
  (var-get total-staked-liquidity)
)

(define-read-only (get-current-emission-rate)
  (var-get current-emission-rate)
)

(define-read-only (get-yield-multiplier (duration-tier uint))
  (map-get? yield-multipliers { duration-tier: duration-tier })
)

;; Pool Management Functions
(define-public (create-liquidity-pool
  (pool-id uint)
  (pool-name (string-ascii 50))
  (stake-token principal)
  (reward-multiplier uint)
)
  (begin
    (asserts! (verify-administrator) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (verify-protocol-active) ERR-POOL-NOT-ACTIVE)
    (asserts! (validate-pool-id pool-id) ERR-INVALID-AMOUNT)
    (asserts! (validate-multiplier reward-multiplier) ERR-INVALID-AMOUNT)
    
    (map-set liquidity-pools
      { pool-identifier: pool-id }
      {
        pool-name: pool-name,
        stake-token-contract: stake-token,
        reward-multiplier: reward-multiplier,
        total-pool-stake: u0,
        accumulated-rewards-per-token: u0,
        last-reward-block: block-height,
        pool-active: true
      }
    )
    (ok pool-id)
  )
)

(define-public (configure-yield-multiplier
  (duration-tier uint)
  (minimum-duration uint)
  (multiplier-percentage uint)
)
  (begin
    (asserts! (verify-administrator) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (validate-multiplier multiplier-percentage) ERR-INVALID-AMOUNT)
    
    (map-set yield-multipliers
      { duration-tier: duration-tier }
      {
        minimum-duration: minimum-duration,
        multiplier-percentage: multiplier-percentage,
        tier-active: true
      }
    )
    (ok true)
  )
)

;; Staking Functions
(define-public (stake-liquidity (pool-id uint) (amount uint) (lock-duration uint))
  (let (
    (pool-data (map-get? liquidity-pools { pool-identifier: pool-id }))
    (existing-stake (map-get? participant-stakes { participant-address: tx-sender, pool-id: pool-id }))
  )
    (asserts! (verify-protocol-active) ERR-POOL-NOT-ACTIVE)
    (asserts! (validate-amount amount) ERR-INVALID-AMOUNT)
    
    (match pool-data
      pool (begin
        (asserts! (get pool-active pool) ERR-POOL-NOT-ACTIVE)
        
        ;; Update pool rewards before staking
        (update-pool-rewards pool-id)
        
        ;; Handle existing or new stake
        (match existing-stake
          current-stake (map-set participant-stakes
            { participant-address: tx-sender, pool-id: pool-id }
            (merge current-stake {
              staked-amount: (+ (get staked-amount current-stake) amount),
              stake-timestamp: block-height,
              lock-expiry: (+ block-height lock-duration),
              last-claim-block: block-height
            })
          )
          (map-set participant-stakes
            { participant-address: tx-sender, pool-id: pool-id }
            {
              staked-amount: amount,
              stake-timestamp: block-height,
              accumulated-rewards: u0,
              last-claim-block: block-height,
              reward-debt: u0,
              lock-expiry: (+ block-height lock-duration)
            }
          )
        )
        
        ;; Update pool totals
        (map-set liquidity-pools
          { pool-identifier: pool-id }
          (merge pool { total-pool-stake: (+ (get total-pool-stake pool) amount) })
        )
        
        (var-set total-staked-liquidity (+ (var-get total-staked-liquidity) amount))
        (ok true)
      )
      ERR-POOL-NOT-ACTIVE
    )
  )
)

(define-public (claim-mining-rewards (pool-id uint))
  (let (
    (stake-data (map-get? participant-stakes { participant-address: tx-sender, pool-id: pool-id }))
    (pending-rewards (calculate-pending-rewards tx-sender pool-id))
  )
    (asserts! (verify-protocol-active) ERR-POOL-NOT-ACTIVE)
    (asserts! (> pending-rewards u0) ERR-REWARDS-CALCULATION-FAILED)
    
    (match stake-data
      stake (begin
        ;; Update pool rewards
        (update-pool-rewards pool-id)
        
        ;; Mint rewards
        (try! (ft-mint? catalyst-reward-token pending-rewards tx-sender))
        
        ;; Update stake record
        (map-set participant-stakes
          { participant-address: tx-sender, pool-id: pool-id }
          (merge stake {
            accumulated-rewards: (+ (get accumulated-rewards stake) pending-rewards),
            last-claim-block: block-height
          })
        )
        (ok pending-rewards)
      )
      ERR-INSUFFICIENT-BALANCE
    )
  )
)

;; Administrative Functions
(define-public (adjust-emission-rate (new-rate uint))
  (begin
    (asserts! (verify-administrator) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (> new-rate u0) ERR-INVALID-AMOUNT)
    (var-set current-emission-rate new-rate)
    (ok true)
  )
)

(define-public (toggle-protocol-status)
  (begin
    (asserts! (verify-administrator) ERR-UNAUTHORIZED-ACCESS)
    (var-set protocol-active (not (var-get protocol-active)))
    (ok (var-get protocol-active))
  )
)

(define-public (emergency-pool-deactivation (pool-id uint))
  (let (
    (pool-data (map-get? liquidity-pools { pool-identifier: pool-id }))
  )
    (asserts! (verify-administrator) ERR-UNAUTHORIZED-ACCESS)
    
    (match pool-data
      pool (begin
        (map-set liquidity-pools
          { pool-identifier: pool-id }
          (merge pool { pool-active: false })
        )
        (ok true)
      )
      ERR-POOL-NOT-ACTIVE
    )
  )
)