;; Vectora Shard - Educational Impact Platform
;; A decentralized platform for funding educational initiatives through outcome-based shards

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-PROJECT-NOT-FOUND (err u101))
(define-constant ERR-INSUFFICIENT-FUNDS (err u102))
(define-constant ERR-MILESTONE-NOT-REACHED (err u103))
(define-constant ERR-ALREADY-FUNDED (err u104))
(define-constant ERR-PROJECT-COMPLETED (err u105))
(define-constant ERR-INVALID-MILESTONE (err u106))

;; Data variables
(define-data-var contract-owner principal tx-sender)
(define-data-var project-counter uint u0)
(define-data-var total-platform-fees uint u0)

;; Project status constants
(define-constant STATUS-FUNDING u1)
(define-constant STATUS-ACTIVE u2)
(define-constant STATUS-COMPLETED u3)
(define-constant STATUS-FAILED u4)

;; Data maps
(define-map projects
  uint
  {
    creator: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    funding-target: uint,
    funding-raised: uint,
    status: uint,
    milestones-count: uint,
    milestones-completed: uint,
    created-at: uint
  }
)

(define-map project-milestones
  {project-id: uint, milestone-id: uint}
  {
    description: (string-ascii 200),
    funding-amount: uint,
    completion-threshold: uint,
    is-completed: bool,
    verified-at: (optional uint)
  }
)

(define-map project-funders
  {project-id: uint, funder: principal}
  {
    amount: uint,
    shards-owned: uint,
    rewards-claimed: uint
  }
)

(define-map user-reputation
  principal
  {
    total-funded: uint,
    successful-projects: uint,
    reputation-score: uint
  }
)

;; Read-only functions
(define-read-only (get-project (project-id uint))
  (map-get? projects project-id)
)

(define-read-only (get-milestone (project-id uint) (milestone-id uint))
  (map-get? project-milestones {project-id: project-id, milestone-id: milestone-id})
)

(define-read-only (get-funder-info (project-id uint) (funder principal))
  (map-get? project-funders {project-id: project-id, funder: funder})
)

(define-read-only (get-user-reputation (user principal))
  (default-to 
    {total-funded: u0, successful-projects: u0, reputation-score: u0}
    (map-get? user-reputation user)
  )
)

(define-read-only (get-project-counter)
  (var-get project-counter)
)

(define-read-only (calculate-shard-value (project-id uint) (funding-amount uint))
  (let (
    (project (unwrap! (get-project project-id) u0))
    (funding-target (get funding-target project))
  )
    (if (> funding-target u0)
      (/ (* funding-amount u1000) funding-target)
      u0
    )
  )
)

;; Private functions
(define-private (update-reputation (user principal) (funded-amount uint) (project-success bool))
  (let (
    (current-rep (get-user-reputation user))
    (new-funded (+ (get total-funded current-rep) funded-amount))
    (new-successful (if project-success 
                      (+ (get successful-projects current-rep) u1)
                      (get successful-projects current-rep)))
    (new-score (+ (get reputation-score current-rep) (if project-success u10 u1)))
  )
    (map-set user-reputation user {
      total-funded: new-funded,
      successful-projects: new-successful,
      reputation-score: new-score
    })
  )
)

;; Public functions
(define-public (create-project 
  (title (string-ascii 100))
  (description (string-ascii 500))
  (funding-target uint)
  (milestones-data (list 10 {description: (string-ascii 200), funding-amount: uint, threshold: uint}))
)
  (let (
    (project-id (+ (var-get project-counter) u1))
    (milestones-count (len milestones-data))
  )
    ;; Create the project
    (map-set projects project-id {
      creator: tx-sender,
      title: title,
      description: description,
      funding-target: funding-target,
      funding-raised: u0,
      status: STATUS-FUNDING,
      milestones-count: milestones-count,
      milestones-completed: u0,
      created-at: block-height
    })
    
    ;; Add milestones
    (fold add-milestone milestones-data {project-id: project-id, milestone-counter: u0})
    
    ;; Update project counter
    (var-set project-counter project-id)
    
    (ok project-id)
  )
)

(define-private (add-milestone 
  (milestone-data {description: (string-ascii 200), funding-amount: uint, threshold: uint})
  (acc {project-id: uint, milestone-counter: uint})
)
  (let (
    (project-id (get project-id acc))
    (milestone-id (+ (get milestone-counter acc) u1))
  )
    (map-set project-milestones 
      {project-id: project-id, milestone-id: milestone-id}
      {
        description: (get description milestone-data),
        funding-amount: (get funding-amount milestone-data),
        completion-threshold: (get threshold milestone-data),
        is-completed: false,
        verified-at: none
      }
    )
    {project-id: project-id, milestone-counter: milestone-id}
  )
)

(define-public (fund-project (project-id uint) (amount uint))
  (let (
    (project (unwrap! (get-project project-id) ERR-PROJECT-NOT-FOUND))
    (current-funding (get funding-raised project))
    (funding-target (get funding-target project))
    (status (get status project))
    (shard-value (calculate-shard-value project-id amount))
    (existing-funder (default-to 
      {amount: u0, shards-owned: u0, rewards-claimed: u0}
      (get-funder-info project-id tx-sender)
    ))
  )
    ;; Check if project is in funding status
    (asserts! (is-eq status STATUS-FUNDING) ERR-ALREADY-FUNDED)
    
    ;; Transfer STX to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Update project funding
    (map-set projects project-id 
      (merge project {funding-raised: (+ current-funding amount)})
    )
    
    ;; Update funder information
    (map-set project-funders 
      {project-id: project-id, funder: tx-sender}
      {
        amount: (+ (get amount existing-funder) amount),
        shards-owned: (+ (get shards-owned existing-funder) shard-value),
        rewards-claimed: (get rewards-claimed existing-funder)
      }
    )
    
    ;; Update funder reputation
    (update-reputation tx-sender amount false)
    
    ;; Check if funding target is reached
    (if (>= (+ current-funding amount) funding-target)
      (map-set projects project-id 
        (merge project {
          funding-raised: (+ current-funding amount),
          status: STATUS-ACTIVE
        })
      )
      true
    )
    
    (ok shard-value)
  )
)

(define-public (verify-milestone (project-id uint) (milestone-id uint) (completion-score uint))
  (let (
    (project (unwrap! (get-project project-id) ERR-PROJECT-NOT-FOUND))
    (milestone (unwrap! (get-milestone project-id milestone-id) ERR-INVALID-MILESTONE))
    (threshold (get completion-threshold milestone))
  )
    ;; Only contract owner can verify (in production, this would be an oracle)
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    
    ;; Check if milestone is already completed
    (asserts! (not (get is-completed milestone)) ERR-MILESTONE-NOT-REACHED)
    
    ;; Check if completion threshold is met
    (asserts! (>= completion-score threshold) ERR-MILESTONE-NOT-REACHED)
    
    ;; Mark milestone as completed
    (map-set project-milestones
      {project-id: project-id, milestone-id: milestone-id}
      (merge milestone {
        is-completed: true,
        verified-at: (some block-height)
      })
    )
    
    ;; Update project milestones completed
    (let (
      (new-completed (+ (get milestones-completed project) u1))
      (total-milestones (get milestones-count project))
    )
      (map-set projects project-id 
        (merge project {milestones-completed: new-completed})
      )
      
      ;; Check if all milestones are completed
      (if (is-eq new-completed total-milestones)
        (begin
          (map-set projects project-id 
            (merge project {
              milestones-completed: new-completed,
              status: STATUS-COMPLETED
            })
          )
          (try! (distribute-milestone-rewards project-id milestone-id))
        )
        (try! (distribute-milestone-rewards project-id milestone-id))
      )
    )
    
    (ok true)
  )
)

(define-public (distribute-milestone-rewards (project-id uint) (milestone-id uint))
  (let (
    (milestone (unwrap! (get-milestone project-id milestone-id) ERR-INVALID-MILESTONE))
    (funding-amount (get funding-amount milestone))
  )
    ;; Only contract owner can distribute rewards
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    
    ;; Check if milestone is completed
    (asserts! (get is-completed milestone) ERR-MILESTONE-NOT-REACHED)
    
    ;; Transfer milestone funding to project creator
    (let (
      (project (unwrap! (get-project project-id) ERR-PROJECT-NOT-FOUND))
      (creator (get creator project))
    )
      (try! (as-contract (stx-transfer? funding-amount tx-sender creator)))
    )
    
    (ok true)
  )
)

(define-public (claim-rewards (project-id uint))
  (let (
    (project (unwrap! (get-project project-id) ERR-PROJECT-NOT-FOUND))
    (funder-info (unwrap! (get-funder-info project-id tx-sender) ERR-NOT-AUTHORIZED))
    (project-status (get status project))
    (shards-owned (get shards-owned funder-info))
    (already-claimed (get rewards-claimed funder-info))
  )
    ;; Only allow claims for completed projects
    (asserts! (is-eq project-status STATUS-COMPLETED) ERR-PROJECT-COMPLETED)
    
    ;; Calculate rewards (simplified - 10% bonus on successful completion)
    (let (
      (base-investment (get amount funder-info))
      (bonus-reward (/ base-investment u10))
      (total-reward (- (+ base-investment bonus-reward) already-claimed))
    )
      (asserts! (> total-reward u0) ERR-INSUFFICIENT-FUNDS)
      
      ;; Transfer rewards
      (try! (as-contract (stx-transfer? total-reward tx-sender tx-sender)))
      
      ;; Update claimed rewards
      (map-set project-funders
        {project-id: project-id, funder: tx-sender}
        (merge funder-info {rewards-claimed: (+ already-claimed total-reward)})
      )
      
      ;; Update reputation for successful project
      (update-reputation tx-sender u0 true)
      
      (ok total-reward)
    )
  )
)

;; Admin functions
(define-public (set-contract-owner (new-owner principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (var-set contract-owner new-owner)
    (ok true)
  )
)