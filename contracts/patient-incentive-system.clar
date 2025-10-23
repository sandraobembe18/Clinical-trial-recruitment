;; Patient Incentive System
;; Clinical trial recruitment and milestone-based compensation

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-ineligible (err u103))
(define-constant err-already-enrolled (err u104))
(define-constant err-milestone-incomplete (err u105))
(define-constant err-milestone-claimed (err u106))
(define-constant err-trial-inactive (err u107))
(define-constant err-insufficient-funds (err u108))

;; Data Variables
(define-data-var trial-nonce uint u0)
(define-data-var participant-nonce uint u0)
(define-data-var milestone-nonce uint u0)

;; Clinical Trials
(define-map clinical-trials
  { trial-id: uint }
  {
    sponsor: principal,
    trial-name: (string-ascii 100),
    total-compensation: uint,
    enrollment-cap: uint,
    current-enrollment: uint,
    start-block: uint,
    end-block: uint,
    is-active: bool,
    total-milestones: uint
  }
)

;; Eligibility Criteria
(define-map eligibility-criteria
  { trial-id: uint, criteria-id: uint }
  {
    criteria-type: (string-ascii 50),
    required-value: uint,
    description: (string-ascii 200)
  }
)

;; Participants
(define-map trial-participants
  { trial-id: uint, participant: principal }
  {
    enrollment-block: uint,
    eligibility-verified: bool,
    milestones-completed: uint,
    total-compensation-received: uint,
    is-active: bool,
    data-consent-granted: bool
  }
)

;; Milestones
(define-map trial-milestones
  { trial-id: uint, milestone-id: uint }
  {
    milestone-name: (string-ascii 100),
    compensation-amount: uint,
    required-completion-blocks: uint,
    description: (string-ascii 200)
  }
)

;; Participant Milestone Status
(define-map participant-milestones
  { trial-id: uint, participant: principal, milestone-id: uint }
  {
    is-completed: bool,
    completion-block: uint,
    is-claimed: bool,
    verified-by: (optional principal)
  }
)

;; Health Data Permissions
(define-map data-permissions
  { trial-id: uint, participant: principal }
  {
    blood-work: bool,
    vitals: bool,
    medical-history: bool,
    imaging: bool,
    genetic-data: bool,
    permission-granted-block: uint
  }
)

;; Payment Pool
(define-map trial-payment-pool
  { trial-id: uint }
  { available-funds: uint, distributed-funds: uint }
)

;; Read-only functions

(define-read-only (get-trial (trial-id uint))
  (map-get? clinical-trials { trial-id: trial-id })
)

(define-read-only (get-participant-info (trial-id uint) (participant principal))
  (map-get? trial-participants { trial-id: trial-id, participant: participant })
)

(define-read-only (get-milestone (trial-id uint) (milestone-id uint))
  (map-get? trial-milestones { trial-id: trial-id, milestone-id: milestone-id })
)

(define-read-only (get-milestone-status (trial-id uint) (participant principal) (milestone-id uint))
  (map-get? participant-milestones { trial-id: trial-id, participant: participant, milestone-id: milestone-id })
)

(define-read-only (get-data-permissions (trial-id uint) (participant principal))
  (map-get? data-permissions { trial-id: trial-id, participant: participant })
)

(define-read-only (get-payment-pool (trial-id uint))
  (map-get? trial-payment-pool { trial-id: trial-id })
)

(define-read-only (calculate-total-compensation (trial-id uint) (participant principal))
  (match (map-get? trial-participants { trial-id: trial-id, participant: participant })
    info (ok (get total-compensation-received info))
    err-not-found
  )
)

;; Public functions

(define-public (create-trial
  (trial-name (string-ascii 100))
  (total-compensation uint)
  (enrollment-cap uint)
  (duration-blocks uint)
  (total-milestones uint))
  (let
    (
      (trial-id (var-get trial-nonce))
    )
    (asserts! (> total-compensation u0) err-owner-only)
    (asserts! (> enrollment-cap u0) err-owner-only)
    (map-set clinical-trials
      { trial-id: trial-id }
      {
        sponsor: tx-sender,
        trial-name: trial-name,
        total-compensation: total-compensation,
        enrollment-cap: enrollment-cap,
        current-enrollment: u0,
        start-block: stacks-block-height,
        end-block: (+ stacks-block-height duration-blocks),
        is-active: true,
        total-milestones: total-milestones
      }
    )
    (map-set trial-payment-pool
      { trial-id: trial-id }
      { available-funds: total-compensation, distributed-funds: u0 }
    )
    (var-set trial-nonce (+ trial-id u1))
    (ok trial-id)
  )
)

(define-public (add-milestone
  (trial-id uint)
  (milestone-id uint)
  (milestone-name (string-ascii 100))
  (compensation-amount uint)
  (required-completion-blocks uint)
  (description (string-ascii 200)))
  (let
    (
      (trial (unwrap! (map-get? clinical-trials { trial-id: trial-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get sponsor trial)) err-unauthorized)
    (map-set trial-milestones
      { trial-id: trial-id, milestone-id: milestone-id }
      {
        milestone-name: milestone-name,
        compensation-amount: compensation-amount,
        required-completion-blocks: required-completion-blocks,
        description: description
      }
    )
    (ok true)
  )
)

(define-public (enroll-participant (trial-id uint))
  (let
    (
      (trial (unwrap! (map-get? clinical-trials { trial-id: trial-id }) err-not-found))
      (existing-participant (map-get? trial-participants { trial-id: trial-id, participant: tx-sender }))
    )
    (asserts! (get is-active trial) err-trial-inactive)
    (asserts! (< (get current-enrollment trial) (get enrollment-cap trial)) err-ineligible)
    (asserts! (is-none existing-participant) err-already-enrolled)
    (asserts! (<= stacks-block-height (get end-block trial)) err-trial-inactive)
    
    (map-set trial-participants
      { trial-id: trial-id, participant: tx-sender }
      {
        enrollment-block: stacks-block-height,
        eligibility-verified: false,
        milestones-completed: u0,
        total-compensation-received: u0,
        is-active: true,
        data-consent-granted: false
      }
    )
    
    (map-set clinical-trials
      { trial-id: trial-id }
      (merge trial { current-enrollment: (+ (get current-enrollment trial) u1) })
    )
    
    (ok true)
  )
)

(define-public (grant-data-permissions
  (trial-id uint)
  (blood-work bool)
  (vitals bool)
  (medical-history bool)
  (imaging bool)
  (genetic-data bool))
  (let
    (
      (participant-info (unwrap! (map-get? trial-participants { trial-id: trial-id, participant: tx-sender }) err-not-found))
    )
    (map-set data-permissions
      { trial-id: trial-id, participant: tx-sender }
      {
        blood-work: blood-work,
        vitals: vitals,
        medical-history: medical-history,
        imaging: imaging,
        genetic-data: genetic-data,
        permission-granted-block: stacks-block-height
      }
    )
    (map-set trial-participants
      { trial-id: trial-id, participant: tx-sender }
      (merge participant-info { data-consent-granted: true })
    )
    (ok true)
  )
)

(define-public (verify-eligibility (trial-id uint) (participant principal))
  (let
    (
      (trial (unwrap! (map-get? clinical-trials { trial-id: trial-id }) err-not-found))
      (participant-info (unwrap! (map-get? trial-participants { trial-id: trial-id, participant: participant }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get sponsor trial)) err-unauthorized)
    (map-set trial-participants
      { trial-id: trial-id, participant: participant }
      (merge participant-info { eligibility-verified: true })
    )
    (ok true)
  )
)

(define-public (complete-milestone (trial-id uint) (milestone-id uint))
  (let
    (
      (participant-info (unwrap! (map-get? trial-participants { trial-id: trial-id, participant: tx-sender }) err-not-found))
      (milestone (unwrap! (map-get? trial-milestones { trial-id: trial-id, milestone-id: milestone-id }) err-not-found))
    )
    (asserts! (get eligibility-verified participant-info) err-ineligible)
    (asserts! (get is-active participant-info) err-unauthorized)
    
    (map-set participant-milestones
      { trial-id: trial-id, participant: tx-sender, milestone-id: milestone-id }
      {
        is-completed: true,
        completion-block: stacks-block-height,
        is-claimed: false,
        verified-by: none
      }
    )
    (ok true)
  )
)

(define-public (claim-milestone-payment (trial-id uint) (milestone-id uint))
  (let
    (
      (milestone-status (unwrap! (map-get? participant-milestones { trial-id: trial-id, participant: tx-sender, milestone-id: milestone-id }) err-not-found))
      (milestone (unwrap! (map-get? trial-milestones { trial-id: trial-id, milestone-id: milestone-id }) err-not-found))
      (participant-info (unwrap! (map-get? trial-participants { trial-id: trial-id, participant: tx-sender }) err-not-found))
      (payment-pool (unwrap! (map-get? trial-payment-pool { trial-id: trial-id }) err-not-found))
      (compensation (get compensation-amount milestone))
    )
    (asserts! (get is-completed milestone-status) err-milestone-incomplete)
    (asserts! (not (get is-claimed milestone-status)) err-milestone-claimed)
    (asserts! (<= compensation (get available-funds payment-pool)) err-insufficient-funds)
    
    ;; Update milestone status
    (map-set participant-milestones
      { trial-id: trial-id, participant: tx-sender, milestone-id: milestone-id }
      (merge milestone-status { is-claimed: true })
    )
    
    ;; Update participant info
    (map-set trial-participants
      { trial-id: trial-id, participant: tx-sender }
      (merge participant-info {
        milestones-completed: (+ (get milestones-completed participant-info) u1),
        total-compensation-received: (+ (get total-compensation-received participant-info) compensation)
      })
    )
    
    ;; Update payment pool
    (map-set trial-payment-pool
      { trial-id: trial-id }
      {
        available-funds: (- (get available-funds payment-pool) compensation),
        distributed-funds: (+ (get distributed-funds payment-pool) compensation)
      }
    )
    
    (ok compensation)
  )
)

(define-public (deactivate-trial (trial-id uint))
  (let
    (
      (trial (unwrap! (map-get? clinical-trials { trial-id: trial-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get sponsor trial)) err-unauthorized)
    (map-set clinical-trials
      { trial-id: trial-id }
      (merge trial { is-active: false })
    )
    (ok true)
  )
)

(define-public (withdraw-participant (trial-id uint))
  (let
    (
      (participant-info (unwrap! (map-get? trial-participants { trial-id: trial-id, participant: tx-sender }) err-not-found))
    )
    (map-set trial-participants
      { trial-id: trial-id, participant: tx-sender }
      (merge participant-info { is-active: false })
    )
    (ok true)
  )
)

;; title: patient-incentive-system
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

