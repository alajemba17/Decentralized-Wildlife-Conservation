;; Decentralized Wildlife Conservation Smart Contract
;; A transparent platform for funding and tracking wildlife conservation efforts

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-insufficient-funds (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-project-inactive (err u105))
(define-constant err-already-funded (err u106))
(define-constant err-milestone-not-ready (err u107))

;; Data variables
(define-data-var next-project-id uint u1)
(define-data-var platform-fee-percentage uint u250) ;; 2.5%

;; Project status enumeration
(define-constant status-active u1)
(define-constant status-funded u2)
(define-constant status-completed u3)
(define-constant status-cancelled u4)

;; Maps
(define-map projects
  { project-id: uint }
  {
    creator: principal,
    title: (string-ascii 100),
    description: (string-utf8 500),
    target-amount: uint,
    raised-amount: uint,
    status: uint,
    created-at: uint,
    deadline: uint,
    category: (string-ascii 50),
    location: (string-ascii 100)
  }
)

(define-map project-funders
  { project-id: uint, funder: principal }
  { amount: uint, funded-at: uint }
)

(define-map project-milestones
  { project-id: uint, milestone-id: uint }
  {
    title: (string-ascii 100),
    description: (string-utf8 300),
    target-amount: uint,
    completed: bool,
    evidence-hash: (optional (string-ascii 64))
  }
)

(define-map project-updates
  { project-id: uint, update-id: uint }
  {
    title: (string-ascii 100),
    content: (string-utf8 1000),
    timestamp: uint,
    author: principal
  }
)

(define-map user-donations
  { user: principal }
  { total-donated: uint, projects-funded: uint }
)

;; Helper functions
(define-read-only (get-project (project-id uint))
  (map-get? projects { project-id: project-id })
)

(define-read-only (get-project-funder (project-id uint) (funder principal))
  (map-get? project-funders { project-id: project-id, funder: funder })
)

(define-read-only (get-milestone (project-id uint) (milestone-id uint))
  (map-get? project-milestones { project-id: project-id, milestone-id: milestone-id })
)

(define-read-only (get-user-stats (user principal))
  (default-to 
    { total-donated: u0, projects-funded: u0 }
    (map-get? user-donations { user: user })
  )
)

(define-read-only (calculate-platform-fee (amount uint))
  (/ (* amount (var-get platform-fee-percentage)) u10000)
)

;; Public functions
(define-public (create-project 
  (title (string-ascii 100))
  (description (string-utf8 500))
  (target-amount uint)
  (deadline uint)
  (category (string-ascii 50))
  (location (string-ascii 100))
)
  (let
    (
      (project-id (var-get next-project-id))
      (current-time (unwrap-panic (get-block-info? time (- block-height u1))))
    )
    (asserts! (> target-amount u0) err-invalid-amount)
    (asserts! (> deadline current-time) err-invalid-amount)
    
    (map-set projects
      { project-id: project-id }
      {
        creator: tx-sender,
        title: title,
        description: description,
        target-amount: target-amount,
        raised-amount: u0,
        status: status-active,
        created-at: current-time,
        deadline: deadline,
        category: category,
        location: location
      }
    )
    
    (var-set next-project-id (+ project-id u1))
    (ok project-id)
  )
)

(define-public (fund-project (project-id uint) (amount uint))
  (let
    (
      (project (unwrap! (get-project project-id) err-not-found))
      (current-time (unwrap-panic (get-block-info? time (- block-height u1))))
      (platform-fee (calculate-platform-fee amount))
      (project-amount (- amount platform-fee))
      (new-raised-amount (+ (get raised-amount project) project-amount))
      (user-stats (get-user-stats tx-sender))
    )
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (is-eq (get status project) status-active) err-project-inactive)
    (asserts! (<= current-time (get deadline project)) err-project-inactive)
    
    ;; Transfer STX from funder
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Transfer platform fee to contract owner
    (try! (as-contract (stx-transfer? platform-fee tx-sender contract-owner)))
    
    ;; Record funding
    (map-set project-funders
      { project-id: project-id, funder: tx-sender }
      { amount: amount, funded-at: current-time }
    )
    
    ;; Update project
    (map-set projects
      { project-id: project-id }
      (merge project { 
        raised-amount: new-raised-amount,
        status: (if (>= new-raised-amount (get target-amount project)) 
                   status-funded 
                   status-active)
      })
    )
    
    ;; Update user stats
    (map-set user-donations
      { user: tx-sender }
      { 
        total-donated: (+ (get total-donated user-stats) amount),
        projects-funded: (+ (get projects-funded user-stats) u1)
      }
    )
    
    (ok true)
  )
)

(define-public (add-milestone 
  (project-id uint)
  (milestone-id uint)
  (title (string-ascii 100))
  (description (string-utf8 300))
  (target-amount uint)
)
  (let
    (
      (project (unwrap! (get-project project-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get creator project)) err-unauthorized)
    (asserts! (> target-amount u0) err-invalid-amount)
    
    (map-set project-milestones
      { project-id: project-id, milestone-id: milestone-id }
      {
        title: title,
        description: description,
        target-amount: target-amount,
        completed: false,
        evidence-hash: none
      }
    )
    
    (ok true)
  )
)

(define-public (complete-milestone 
  (project-id uint)
  (milestone-id uint)
  (evidence-hash (string-ascii 64))
)
  (let
    (
      (project (unwrap! (get-project project-id) err-not-found))
      (milestone (unwrap! (get-milestone project-id milestone-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get creator project)) err-unauthorized)
    (asserts! (not (get completed milestone)) err-milestone-not-ready)
    
    (map-set project-milestones
      { project-id: project-id, milestone-id: milestone-id }
      (merge milestone { 
        completed: true,
        evidence-hash: (some evidence-hash)
      })
    )
    
    (ok true)
  )
)

(define-public (add-project-update
  (project-id uint)
  (update-id uint)
  (title (string-ascii 100))
  (content (string-utf8 1000))
)
  (let
    (
      (project (unwrap! (get-project project-id) err-not-found))
      (current-time (unwrap-panic (get-block-info? time (- block-height u1))))
    )
    (asserts! (is-eq tx-sender (get creator project)) err-unauthorized)
    
    (map-set project-updates
      { project-id: project-id, update-id: update-id }
      {
        title: title,
        content: content,
        timestamp: current-time,
        author: tx-sender
      }
    )
    
    (ok true)
  )
)

(define-public (withdraw-funds (project-id uint))
  (let
    (
      (project (unwrap! (get-project project-id) err-not-found))
      (withdraw-amount (get raised-amount project))
    )
    (asserts! (is-eq tx-sender (get creator project)) err-unauthorized)
    (asserts! (is-eq (get status project) status-funded) err-project-inactive)
    (asserts! (> withdraw-amount u0) err-insufficient-funds)
    
    ;; Transfer funds to project creator
    (try! (as-contract (stx-transfer? withdraw-amount tx-sender (get creator project))))
    
    ;; Update project status
    (map-set projects
      { project-id: project-id }
      (merge project { 
        status: status-completed,
        raised-amount: u0
      })
    )
    
    (ok withdraw-amount)
  )
)

(define-public (cancel-project (project-id uint))
  (let
    (
      (project (unwrap! (get-project project-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get creator project)) err-unauthorized)
    (asserts! (is-eq (get status project) status-active) err-project-inactive)
    
    (map-set projects
      { project-id: project-id }
      (merge project { status: status-cancelled })
    )
    
    (ok true)
  )
)

;; Admin functions
(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee u1000) err-invalid-amount) ;; Max 10%
    (var-set platform-fee-percentage new-fee)
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-next-project-id)
  (var-get next-project-id)
)

(define-read-only (get-platform-fee)
  (var-get platform-fee-percentage)
)

(define-read-only (get-project-update (project-id uint) (update-id uint))
  (map-get? project-updates { project-id: project-id, update-id: update-id })
)