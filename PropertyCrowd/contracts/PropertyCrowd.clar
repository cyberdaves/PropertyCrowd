;; PropertyCrowd - Tokenized Real Estate Platform
;; A smart contract for fractional ownership of real estate projects

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-insufficient-funds (err u103))
(define-constant err-project-closed (err u104))
(define-constant err-project-funded (err u105))
(define-constant err-unauthorized (err u106))
(define-constant err-invalid-amount (err u107))
(define-constant err-no-tokens (err u108))

;; Data Variables
(define-data-var project-nonce uint u0)

;; Data Maps
(define-map projects
  uint
  {
    creator: principal,
    name: (string-ascii 100),
    description: (string-ascii 500),
    location: (string-ascii 100),
    target-amount: uint,
    raised-amount: uint,
    token-price: uint,
    total-tokens: uint,
    tokens-sold: uint,
    is-active: bool,
    is-funded: bool,
    created-at: uint
  }
)

(define-map investments
  { project-id: uint, investor: principal }
  { tokens-owned: uint, amount-invested: uint }
)

(define-map project-investors
  uint
  (list 500 principal)
)

;; Read-only functions
(define-read-only (get-project (project-id uint))
  (map-get? projects project-id)
)

(define-read-only (get-investment (project-id uint) (investor principal))
  (map-get? investments { project-id: project-id, investor: investor })
)

(define-read-only (get-project-investors (project-id uint))
  (default-to (list) (map-get? project-investors project-id))
)

(define-read-only (get-total-projects)
  (var-get project-nonce)
)

;; Public functions

;; Create a new real estate project
(define-public (create-project 
  (name (string-ascii 100))
  (description (string-ascii 500))
  (location (string-ascii 100))
  (target-amount uint)
  (total-tokens uint))
  
  (let
    (
      (project-id (+ (var-get project-nonce) u1))
      (token-price (/ target-amount total-tokens))
    )
    
    (asserts! (> target-amount u0) err-invalid-amount)
    (asserts! (> total-tokens u0) err-invalid-amount)
    
    (map-set projects project-id
      {
        creator: tx-sender,
        name: name,
        description: description,
        location: location,
        target-amount: target-amount,
        raised-amount: u0,
        token-price: token-price,
        total-tokens: total-tokens,
        tokens-sold: u0,
        is-active: true,
        is-funded: false,
        created-at: stacks-block-height
      }
    )
    
    (var-set project-nonce project-id)
    (ok project-id)
  )
)

;; Invest in a project
(define-public (invest (project-id uint) (token-amount uint))
  (let
    (
      (project (unwrap! (map-get? projects project-id) err-not-found))
      (investment-amount (* token-amount (get token-price project)))
      (current-investment (default-to 
        { tokens-owned: u0, amount-invested: u0 }
        (map-get? investments { project-id: project-id, investor: tx-sender })
      ))
      (new-tokens-sold (+ (get tokens-sold project) token-amount))
      (new-raised-amount (+ (get raised-amount project) investment-amount))
      (current-investors (default-to (list) (map-get? project-investors project-id)))
    )
    
    (asserts! (get is-active project) err-project-closed)
    (asserts! (not (get is-funded project)) err-project-funded)
    (asserts! (<= new-tokens-sold (get total-tokens project)) err-insufficient-funds)
    (asserts! (> token-amount u0) err-invalid-amount)
    
    ;; Transfer STX from investor to contract
    (try! (stx-transfer? investment-amount tx-sender (as-contract tx-sender)))
    
    ;; Update investment record
    (map-set investments
      { project-id: project-id, investor: tx-sender }
      {
        tokens-owned: (+ (get tokens-owned current-investment) token-amount),
        amount-invested: (+ (get amount-invested current-investment) investment-amount)
      }
    )
    
    ;; Add investor to project investors list if not already present
    (if (is-none (index-of current-investors tx-sender))
      (map-set project-investors project-id (unwrap-panic (as-max-len? (append current-investors tx-sender) u500)))
      true
    )
    
    ;; Update project
    (map-set projects project-id
      (merge project {
        tokens-sold: new-tokens-sold,
        raised-amount: new-raised-amount,
        is-funded: (>= new-raised-amount (get target-amount project))
      })
    )
    
    (ok true)
  )
)

;; Withdraw funds (project creator only, when funded)
(define-public (withdraw-funds (project-id uint))
  (let
    (
      (project (unwrap! (map-get? projects project-id) err-not-found))
    )
    
    (asserts! (is-eq tx-sender (get creator project)) err-unauthorized)
    (asserts! (get is-funded project) err-project-funded)
    
    ;; Transfer raised funds to project creator
    (try! (as-contract (stx-transfer? (get raised-amount project) tx-sender (get creator project))))
    
    ;; Deactivate project
    (map-set projects project-id
      (merge project { is-active: false })
    )
    
    (ok true)
  )
)

;; Close a project (creator only, if not funded)
(define-public (close-project (project-id uint))
  (let
    (
      (project (unwrap! (map-get? projects project-id) err-not-found))
    )
    
    (asserts! (is-eq tx-sender (get creator project)) err-unauthorized)
    (asserts! (not (get is-funded project)) err-project-funded)
    
    (map-set projects project-id
      (merge project { is-active: false })
    )
    
    (ok true)
  )
)

;; Refund investment (if project closed and not funded)
(define-public (refund (project-id uint))
  (let
    (
      (project (unwrap! (map-get? projects project-id) err-not-found))
      (investment (unwrap! (map-get? investments { project-id: project-id, investor: tx-sender }) err-no-tokens))
    )
    
    (asserts! (not (get is-active project)) err-project-closed)
    (asserts! (not (get is-funded project)) err-project-funded)
    (asserts! (> (get amount-invested investment) u0) err-invalid-amount)
    
    ;; Transfer refund to investor
    (try! (as-contract (stx-transfer? (get amount-invested investment) tx-sender tx-sender)))
    
    ;; Clear investment
    (map-delete investments { project-id: project-id, investor: tx-sender })
    
    (ok true)
  )
)