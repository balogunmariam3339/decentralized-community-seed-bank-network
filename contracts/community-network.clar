;; Community Network Contract
;; Handles community formation, exchanges, and collaborative farming

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u401))
(define-constant ERR_COMMUNITY_NOT_FOUND (err u404))
(define-constant ERR_INVALID_INPUT (err u400))
(define-constant ERR_ALREADY_MEMBER (err u409))
(define-constant ERR_NOT_MEMBER (err u403))
(define-constant ERR_EXCHANGE_NOT_FOUND (err u405))
(define-constant ERR_INSUFFICIENT_REPUTATION (err u407))
(define-constant ERR_PROJECT_NOT_FOUND (err u408))

;; Exchange status constants
(define-constant EXCHANGE_PENDING u1)
(define-constant EXCHANGE_ACCEPTED u2)
(define-constant EXCHANGE_COMPLETED u3)
(define-constant EXCHANGE_CANCELLED u4)

;; Project status constants
(define-constant PROJECT_ACTIVE u1)
(define-constant PROJECT_COMPLETED u2)
(define-constant PROJECT_PAUSED u3)
(define-constant PROJECT_CANCELLED u4)

;; Data Variables
(define-data-var next-community-id uint u1)
(define-data-var next-exchange-id uint u1)
(define-data-var next-project-id uint u1)

;; Data Maps
(define-map communities
  { community-id: uint }
  {
    name: (string-utf8 100),
    description: (string-utf8 500),
    location: (string-utf8 150),
    focus-areas: (list 10 (string-ascii 50)),
    admin: principal,
    member-count: uint,
    total-exchanges: uint,
    reputation-score: uint,
    is-active: bool,
    created-at: uint,
    contact-info: (string-utf8 200)
  }
)

(define-map community-members
  { community-id: uint, member: principal }
  {
    joined-at: uint,
    role: (string-ascii 20),
    contribution-score: uint,
    exchanges-completed: uint,
    is-active: bool
  }
)

(define-map member-communities
  { member: principal }
  {
    community-ids: (list 20 uint),
    primary-community: (optional uint),
    total-contributions: uint,
    network-reputation: uint
  }
)

(define-map seed-exchanges
  { exchange-id: uint }
  {
    initiator: principal,
    recipient: (optional principal),
    initiator-community: uint,
    recipient-community: (optional uint),
    offered-seeds: (list 20 uint),
    requested-seeds: (list 20 uint),
    exchange-type: (string-ascii 30),
    status: uint,
    completion-date: (optional uint),
    rating: (optional uint),
    notes: (string-utf8 400),
    created-at: uint,
    expires-at: uint
  }
)

(define-map collaborative-projects
  { project-id: uint }
  {
    title: (string-utf8 150),
    description: (string-utf8 800),
    lead-community: uint,
    participating-communities: (list 15 uint),
    project-type: (string-ascii 40),
    goals: (list 10 (string-utf8 200)),
    resources-needed: (list 20 (string-utf8 100)),
    resources-committed: (list 20 (string-utf8 100)),
    timeline: (string-utf8 300),
    status: uint,
    progress-updates: (list 50 (string-utf8 300)),
    created-by: principal,
    created-at: uint,
    target-completion: uint
  }
)

(define-map project-participation
  { project-id: uint, community-id: uint }
  {
    contribution-type: (string-ascii 50),
    resources-committed: (list 10 (string-utf8 100)),
    progress-contributions: uint,
    joined-at: uint,
    is-active: bool
  }
)

(define-map mutual-aid-requests
  { request-id: uint }
  {
    requester: principal,
    community-id: uint,
    request-type: (string-ascii 40),
    description: (string-utf8 400),
    urgency-level: uint,
    resources-needed: (list 15 (string-utf8 100)),
    fulfilled-by: (list 10 principal),
    status: uint,
    created-at: uint,
    deadline: uint
  }
)

;; Private Functions
(define-private (is-community-admin (community-id uint) (user principal))
  (match (map-get? communities { community-id: community-id })
    community (is-eq (get admin community) user)
    false
  )
)

(define-private (is-community-member (community-id uint) (user principal))
  (is-some (map-get? community-members { community-id: community-id, member: user }))
)

(define-private (add-member-to-community (community-id uint) (member principal) (role (string-ascii 20)))
  (let 
    (
      (current-members (default-to 
        { community-ids: (list), primary-community: none, total-contributions: u0, network-reputation: u100 }
        (map-get? member-communities { member: member })
      ))
    )
    (map-set community-members { community-id: community-id, member: member }
      {
        joined-at: block-height,
        role: role,
        contribution-score: u0,
        exchanges-completed: u0,
        is-active: true
      }
    )
    
    (map-set member-communities { member: member }
      (merge current-members
        {
          community-ids: (unwrap! (as-max-len? (append (get community-ids current-members) community-id) u20) (err u999)),
          primary-community: (if (is-none (get primary-community current-members)) (some community-id) (get primary-community current-members))
        }
      )
    )
    (ok true)
  )
)

(define-private (update-community-stats (community-id uint) (exchange-completed bool))
  (match (map-get? communities { community-id: community-id })
    community (begin
      (map-set communities { community-id: community-id }
        (merge community
          {
            total-exchanges: (if exchange-completed (+ (get total-exchanges community) u1) (get total-exchanges community))
          }
        )
      )
      (ok true)
    )
    (err ERR_COMMUNITY_NOT_FOUND)
  )
)

;; Public Functions

;; Create new community
(define-public (create-community
  (name (string-utf8 100))
  (description (string-utf8 500))
  (location (string-utf8 150))
  (focus-areas (list 10 (string-ascii 50)))
  (contact-info (string-utf8 200))
)
  (let 
    (
      (community-id (var-get next-community-id))
    )
    (asserts! (> (len name) u0) ERR_INVALID_INPUT)
    (asserts! (> (len description) u0) ERR_INVALID_INPUT)
    
    (map-set communities { community-id: community-id }
      {
        name: name,
        description: description,
        location: location,
        focus-areas: focus-areas,
        admin: tx-sender,
        member-count: u1,
        total-exchanges: u0,
        reputation-score: u100,
        is-active: true,
        created-at: block-height,
        contact-info: contact-info
      }
    )
    
    ;; Add creator as first member with admin role
    (try! (add-member-to-community community-id tx-sender "admin"))
    
    (var-set next-community-id (+ community-id u1))
    (ok community-id)
  )
)

;; Join community
(define-public (join-community (community-id uint))
  (let 
    (
      (community-data (unwrap! (map-get? communities { community-id: community-id }) ERR_COMMUNITY_NOT_FOUND))
    )
    (asserts! (get is-active community-data) ERR_COMMUNITY_NOT_FOUND)
    (asserts! (not (is-community-member community-id tx-sender)) ERR_ALREADY_MEMBER)
    
    ;; Add member to community
    (try! (add-member-to-community community-id tx-sender "member"))
    
    ;; Update community member count
    (map-set communities { community-id: community-id }
      (merge community-data
        {
          member-count: (+ (get member-count community-data) u1)
        }
      )
    )
    (ok true)
  )
)

;; Create seed exchange offer
(define-public (create-exchange-offer
  (community-id uint)
  (offered-seeds (list 20 uint))
  (requested-seeds (list 20 uint))
  (exchange-type (string-ascii 30))
  (notes (string-utf8 400))
  (expires-at uint)
)
  (let 
    (
      (exchange-id (var-get next-exchange-id))
    )
    (asserts! (is-community-member community-id tx-sender) ERR_NOT_MEMBER)
    (asserts! (> expires-at block-height) ERR_INVALID_INPUT)
    (asserts! (> (len offered-seeds) u0) ERR_INVALID_INPUT)
    
    (map-set seed-exchanges { exchange-id: exchange-id }
      {
        initiator: tx-sender,
        recipient: none,
        initiator-community: community-id,
        recipient-community: none,
        offered-seeds: offered-seeds,
        requested-seeds: requested-seeds,
        exchange-type: exchange-type,
        status: EXCHANGE_PENDING,
        completion-date: none,
        rating: none,
        notes: notes,
        created-at: block-height,
        expires-at: expires-at
      }
    )
    
    (var-set next-exchange-id (+ exchange-id u1))
    (ok exchange-id)
  )
)

;; Accept exchange offer
(define-public (accept-exchange-offer (exchange-id uint) (recipient-community uint))
  (let 
    (
      (exchange-data (unwrap! (map-get? seed-exchanges { exchange-id: exchange-id }) ERR_EXCHANGE_NOT_FOUND))
    )
    (asserts! (is-community-member recipient-community tx-sender) ERR_NOT_MEMBER)
    (asserts! (is-eq (get status exchange-data) EXCHANGE_PENDING) ERR_INVALID_INPUT)
    (asserts! (> (get expires-at exchange-data) block-height) ERR_INVALID_INPUT)
    (asserts! (not (is-eq tx-sender (get initiator exchange-data))) ERR_INVALID_INPUT)
    
    (map-set seed-exchanges { exchange-id: exchange-id }
      (merge exchange-data
        {
          recipient: (some tx-sender),
          recipient-community: (some recipient-community),
          status: EXCHANGE_ACCEPTED
        }
      )
    )
    (ok true)
  )
)

;; Complete exchange
(define-public (complete-exchange (exchange-id uint) (rating uint))
  (let 
    (
      (exchange-data (unwrap! (map-get? seed-exchanges { exchange-id: exchange-id }) ERR_EXCHANGE_NOT_FOUND))
    )
    (asserts! (or (is-eq tx-sender (get initiator exchange-data))
                  (match (get recipient exchange-data)
                    recipient (is-eq tx-sender recipient)
                    false)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status exchange-data) EXCHANGE_ACCEPTED) ERR_INVALID_INPUT)
    (asserts! (and (>= rating u1) (<= rating u5)) ERR_INVALID_INPUT)
    
    (map-set seed-exchanges { exchange-id: exchange-id }
      (merge exchange-data
        {
          status: EXCHANGE_COMPLETED,
          completion-date: (some block-height),
          rating: (some rating)
        }
      )
    )
    
    ;; Update community and member statistics
    (unwrap! (update-community-stats (get initiator-community exchange-data) true) (err u999))
    (match (get recipient-community exchange-data)
      recipient-comm (unwrap! (update-community-stats recipient-comm true) (err u999))
      true
    )
    
    (ok true)
  )
)

;; Create collaborative project
(define-public (create-collaborative-project
  (title (string-utf8 150))
  (description (string-utf8 800))
  (lead-community uint)
  (project-type (string-ascii 40))
  (goals (list 10 (string-utf8 200)))
  (resources-needed (list 20 (string-utf8 100)))
  (timeline (string-utf8 300))
  (target-completion uint)
)
  (let 
    (
      (project-id (var-get next-project-id))
    )
    (asserts! (is-community-member lead-community tx-sender) ERR_NOT_MEMBER)
    (asserts! (> (len title) u0) ERR_INVALID_INPUT)
    (asserts! (> target-completion block-height) ERR_INVALID_INPUT)
    
    (map-set collaborative-projects { project-id: project-id }
      {
        title: title,
        description: description,
        lead-community: lead-community,
        participating-communities: (list lead-community),
        project-type: project-type,
        goals: goals,
        resources-needed: resources-needed,
        resources-committed: (list),
        timeline: timeline,
        status: PROJECT_ACTIVE,
        progress-updates: (list),
        created-by: tx-sender,
        created-at: block-height,
        target-completion: target-completion
      }
    )
    
    ;; Add lead community as participant
    (map-set project-participation { project-id: project-id, community-id: lead-community }
      {
        contribution-type: "lead",
        resources-committed: (list),
        progress-contributions: u0,
        joined-at: block-height,
        is-active: true
      }
    )
    
    (var-set next-project-id (+ project-id u1))
    (ok project-id)
  )
)

;; Join collaborative project
(define-public (join-project
  (project-id uint)
  (community-id uint)
  (contribution-type (string-ascii 50))
  (resources-committed (list 10 (string-utf8 100)))
)
  (let 
    (
      (project-data (unwrap! (map-get? collaborative-projects { project-id: project-id }) ERR_PROJECT_NOT_FOUND))
    )
    (asserts! (is-community-member community-id tx-sender) ERR_NOT_MEMBER)
    (asserts! (is-eq (get status project-data) PROJECT_ACTIVE) ERR_INVALID_INPUT)
    (asserts! (is-none (map-get? project-participation { project-id: project-id, community-id: community-id })) ERR_ALREADY_MEMBER)
    
    (map-set project-participation { project-id: project-id, community-id: community-id }
      {
        contribution-type: contribution-type,
        resources-committed: resources-committed,
        progress-contributions: u0,
        joined-at: block-height,
        is-active: true
      }
    )
    
    ;; Update project participating communities
    (map-set collaborative-projects { project-id: project-id }
      (merge project-data
        {
          participating-communities: (unwrap! (as-max-len? (append (get participating-communities project-data) community-id) u15) (err u999))
        }
      )
    )
    
    (ok true)
  )
)

;; Update project progress
(define-public (update-project-progress (project-id uint) (progress-update (string-utf8 300)))
  (let 
    (
      (project-data (unwrap! (map-get? collaborative-projects { project-id: project-id }) ERR_PROJECT_NOT_FOUND))
    )
    (asserts! (or (is-eq tx-sender (get created-by project-data))
                  (is-some (map-get? project-participation { project-id: project-id, community-id: (get lead-community project-data) })))
              ERR_NOT_AUTHORIZED)
    
    (map-set collaborative-projects { project-id: project-id }
      (merge project-data
        {
          progress-updates: (unwrap! (as-max-len? (append (get progress-updates project-data) progress-update) u50) (err u999))
        }
      )
    )
    (ok true)
  )
)

;; Update member contribution score
(define-public (update-member-contribution (community-id uint) (member principal) (score-increase uint))
  (let 
    (
      (member-data (unwrap! (map-get? community-members { community-id: community-id, member: member }) ERR_NOT_MEMBER))
    )
    (asserts! (is-community-admin community-id tx-sender) ERR_NOT_AUTHORIZED)
    
    (map-set community-members { community-id: community-id, member: member }
      (merge member-data
        {
          contribution-score: (+ (get contribution-score member-data) score-increase)
        }
      )
    )
    (ok true)
  )
)

;; Read-only Functions

;; Get community info
(define-read-only (get-community (community-id uint))
  (map-get? communities { community-id: community-id })
)

;; Get community member info
(define-read-only (get-member-info (community-id uint) (member principal))
  (map-get? community-members { community-id: community-id, member: member })
)

;; Get member's communities
(define-read-only (get-member-communities (member principal))
  (map-get? member-communities { member: member })
)

;; Get exchange info
(define-read-only (get-exchange (exchange-id uint))
  (map-get? seed-exchanges { exchange-id: exchange-id })
)

;; Get project info
(define-read-only (get-project (project-id uint))
  (map-get? collaborative-projects { project-id: project-id })
)

;; Get project participation
(define-read-only (get-project-participation (project-id uint) (community-id uint))
  (map-get? project-participation { project-id: project-id, community-id: community-id })
)

;; Check if user is community member
(define-read-only (is-member (community-id uint) (user principal))
  (is-community-member community-id user)
)

;; Check if user is community admin
(define-read-only (is-admin (community-id uint) (user principal))
  (is-community-admin community-id user)
)

;; Get next community ID
(define-read-only (get-next-community-id)
  (var-get next-community-id)
)

;; Get next exchange ID
(define-read-only (get-next-exchange-id)
  (var-get next-exchange-id)
)

;; Get next project ID
(define-read-only (get-next-project-id)
  (var-get next-project-id)
)

