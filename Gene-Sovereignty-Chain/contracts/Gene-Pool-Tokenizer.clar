;; BioDiversity Asset Registry (BDAR) - Genetic Resource Tokenization Platform
;; 
;; A comprehensive smart contract system for tokenizing genetic resources with integrated
;; compliance tracking, research licensing, and benefit-sharing mechanisms.
;; 
;; Features:
;; - Secure tokenization of biological genetic materials
;; - Automated compliance with international biodiversity protocols
;; - Research licensing with customizable terms and royalty structures  
;; - Transparent benefit-sharing for indigenous and local communities
;; - Full traceability of genetic resource usage and transactions

;; CONSTANTS & ERROR DEFINITIONS

;; Contract Configuration
(define-constant contract-owner tx-sender)
(define-constant max-royalty-basis-points u10000) ;; 100% in basis points
(define-constant min-license-duration-blocks u144) ;; ~1 day in blocks
(define-constant compliance-grace-period-blocks u1008) ;; ~1 week in blocks

;; Error Constants - Validation & Authorization
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-INVALID-TOKEN-ID (err u101))
(define-constant ERR-INSUFFICIENT-BALANCE (err u102))
(define-constant ERR-INVALID-AMOUNT (err u103))
(define-constant ERR-RESOURCE-ALREADY-EXISTS (err u104))
(define-constant ERR-TRANSFER-FAILED (err u105))
(define-constant ERR-INADEQUATE-FUNDS (err u106))
(define-constant ERR-INVALID-LICENSE-PARAMS (err u107))
(define-constant ERR-LICENSE-EXPIRED (err u108))
(define-constant ERR-COMPLIANCE-VIOLATION (err u109))
(define-constant ERR-ADMIN-ONLY (err u110))
(define-constant ERR-RESOURCE-NOT-FOUND (err u111))
(define-constant ERR-INVALID-ROYALTY-RATE (err u112))
(define-constant ERR-CONTRACT-PAUSED (err u113))
(define-constant ERR-INVALID-INPUT (err u114))

;; STATE VARIABLES
(define-data-var next-token-id uint u1)
(define-data-var is-contract-active bool true)
(define-data-var total-resources-tokenized uint u0)
(define-data-var is-compliance-enforced-globally bool true)

;; DATA STORAGE STRUCTURES
;; Primary genetic resource registry
(define-map genetic-resources
  { token-id: uint }
  {
    custodian: principal,
    common-name: (string-ascii 64),
    scientific-name: (string-ascii 128),
    origin-country: (string-ascii 32),
    collection-date: uint,
    genetic-hash: (buff 32),
    max-supply: uint,
    circulating-supply: uint,
    license-type: (string-ascii 32),
    license-duration: uint,
    royalty-rate: uint,
    is-compliant: bool,
    metadata-uri: (string-ascii 256)
  }
)

;; Token ownership and balance tracking
(define-map token-balances
  { token-id: uint, owner: principal }
  { balance: uint }
)

;; Transfer authorization and spending limits
(define-map spending-allowances
  { token-id: uint, owner: principal, spender: principal }
  { allowance: uint }
)

;; Research and commercial licensing agreements
(define-map license-agreements
  { license-id: uint }
  {
    resource-id: uint,
    licensee: principal,
    access-type: (string-ascii 32),
    start-block: uint,
    end-block: uint,
    terms: (string-ascii 512),
    royalty-percentage: uint,
    is-active: bool
  }
)

;; International compliance and regulatory tracking
(define-map compliance-records
  { token-id: uint }
  {
    nagoya-compliant: bool,
    cbd-compliant: bool,
    ethics-approved: bool,
    benefit-sharing-active: bool,
    last-verified: uint
  }
)

;; Benefit sharing and royalty distribution
(define-map benefit-recipients
  { token-id: uint, beneficiary: principal }
  { share-percentage: uint }
)

;; PRIVATE UTILITY FUNCTIONS
(define-private (is-contract-owner)
  (is-eq tx-sender contract-owner)
)

(define-private (is-resource-custodian (token-id uint) (caller principal))
  (match (map-get? genetic-resources { token-id: token-id })
    resource-data (is-eq (get custodian resource-data) caller)
    false
  )
)

(define-private (get-balance-or-default (token-id uint) (account principal))
  (default-to u0 (get balance 
    (map-get? token-balances { token-id: token-id, owner: account })))
)

(define-private (update-circulating-supply (token-id uint) (amount uint) (is-increase bool))
  (match (map-get? genetic-resources { token-id: token-id })
    resource-data
    (let ((current-supply (get circulating-supply resource-data)))
      (map-set genetic-resources
        { token-id: token-id }
        (merge resource-data {
          circulating-supply: (if is-increase
            (+ current-supply amount)
            (if (>= current-supply amount)
              (- current-supply amount)
              u0))
        })
      )
      (ok true)
    )
    ERR-RESOURCE-NOT-FOUND
  )
)

(define-private (check-contract-active)
  (if (var-get is-contract-active)
    (ok true)
    ERR-CONTRACT-PAUSED)
)

(define-private (check-compliance-status (token-id uint))
  (if (var-get is-compliance-enforced-globally)
    (match (map-get? genetic-resources { token-id: token-id })
      resource-data 
      (if (get is-compliant resource-data)
        (ok true)
        ERR-COMPLIANCE-VIOLATION)
      ERR-RESOURCE-NOT-FOUND)
    (ok true))
)

;; Input validation helpers
(define-private (is-valid-string (input (string-ascii 64)))
  (and (> (len input) u0) (<= (len input) u64))
)

(define-private (is-valid-long-string (input (string-ascii 128)))
  (and (> (len input) u0) (<= (len input) u128))
)

(define-private (is-valid-country-code (input (string-ascii 32)))
  (and (> (len input) u0) (<= (len input) u32))
)

(define-private (is-valid-category (input (string-ascii 32)))
  (and (> (len input) u0) (<= (len input) u32))
)

(define-private (is-valid-uri (input (string-ascii 256)))
  (and (> (len input) u0) (<= (len input) u256))
)

(define-private (is-valid-timestamp (timestamp uint))
  (and (> timestamp u0) (<= timestamp (+ stacks-block-height u52560000)))
)

(define-private (is-valid-hash (hash (buff 32)))
  (is-eq (len hash) u32)
)

(define-private (is-not-contract-address (address principal))
  (not (is-eq address (as-contract tx-sender)))
)

(define-private (does-resource-exist (token-id uint))
  (is-some (map-get? genetic-resources { token-id: token-id }))
)

(define-private (does-license-exist (license-id uint))
  (is-some (map-get? license-agreements { license-id: license-id }))
)

;; CORE TOKEN MANAGEMENT FUNCTIONS
;; Register and tokenize new genetic resource
(define-public (register-genetic-resource
    (common-name (string-ascii 64))
    (scientific-name (string-ascii 128))
    (origin-country (string-ascii 32))
    (collection-date uint)
    (genetic-hash (buff 32))
    (max-supply uint)
    (license-type (string-ascii 32))
    (license-duration uint)
    (royalty-rate uint)
    (metadata-uri (string-ascii 256))
  )
  (let (
    (new-token-id (var-get next-token-id))
  )
    (try! (check-contract-active))
    
    ;; Input validation
    (asserts! (and (> (len common-name) u0) (<= (len common-name) u64)) ERR-INVALID-INPUT)
    (asserts! (and (> (len scientific-name) u0) (<= (len scientific-name) u128)) ERR-INVALID-INPUT)
    (asserts! (and (> (len origin-country) u0) (<= (len origin-country) u32)) ERR-INVALID-INPUT)
    (asserts! (and (> collection-date u0) (<= collection-date (+ stacks-block-height u52560000))) ERR-INVALID-INPUT)
    (asserts! (is-eq (len genetic-hash) u32) ERR-INVALID-INPUT)
    (asserts! (and (> (len license-type) u0) (<= (len license-type) u32)) ERR-INVALID-INPUT)
    (asserts! (and (> (len metadata-uri) u0) (<= (len metadata-uri) u256)) ERR-INVALID-INPUT)
    
    ;; Business logic validation
    (asserts! (> max-supply u0) ERR-INVALID-AMOUNT)
    (asserts! (<= royalty-rate max-royalty-basis-points) ERR-INVALID-ROYALTY-RATE)
    (asserts! (>= license-duration min-license-duration-blocks) ERR-INVALID-LICENSE-PARAMS)
    
    ;; Register the new genetic resource
    (map-set genetic-resources
      { token-id: new-token-id }
      {
        custodian: tx-sender,
        common-name: common-name,
        scientific-name: scientific-name,
        origin-country: origin-country,
        collection-date: collection-date,
        genetic-hash: genetic-hash,
        max-supply: max-supply,
        circulating-supply: u0,
        license-type: license-type,
        license-duration: license-duration,
        royalty-rate: royalty-rate,
        is-compliant: false,
        metadata-uri: metadata-uri
      }
    )
    
    ;; Allocate initial supply to custodian
    (map-set token-balances
      { token-id: new-token-id, owner: tx-sender }
      { balance: max-supply }
    )
    
    ;; Update global state
    (var-set next-token-id (+ new-token-id u1))
    (var-set total-resources-tokenized (+ (var-get total-resources-tokenized) max-supply))
    
    (print { 
      event: "resource-registered", 
      token-id: new-token-id, 
      custodian: tx-sender,
      name: common-name
    })
    (ok new-token-id)
  )
)

;; Transfer tokens between accounts
(define-public (transfer-tokens (token-id uint) (amount uint) (sender principal) (recipient principal))
  (let (
    (sender-balance (get-balance-or-default token-id sender))
    (recipient-balance (get-balance-or-default token-id recipient))
  )
    (try! (check-contract-active))
    (try! (check-compliance-status token-id))
    
    ;; Input validation
    (asserts! (is-not-contract-address recipient) ERR-INVALID-INPUT)
    (asserts! (not (is-eq sender recipient)) ERR-INVALID-INPUT)
    (asserts! (is-eq tx-sender sender) ERR-UNAUTHORIZED)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (>= sender-balance amount) ERR-INSUFFICIENT-BALANCE)
    (asserts! (does-resource-exist token-id) ERR-RESOURCE-NOT-FOUND)
    
    ;; Update sender balance
    (map-set token-balances
      { token-id: token-id, owner: sender }
      { balance: (- sender-balance amount) }
    )
    
    ;; Update recipient balance
    (map-set token-balances
      { token-id: token-id, owner: recipient }
      { balance: (+ recipient-balance amount) }
    )
    
    (print { 
      event: "tokens-transferred", 
      token-id: token-id, 
      amount: amount, 
      from: sender, 
      to: recipient 
    })
    (ok true)
  )
)

;; Approve spending allowance for third party
(define-public (approve-spending (token-id uint) (spender principal) (amount uint))
  (begin
    (try! (check-contract-active))
    
    ;; Input validation
    (asserts! (does-resource-exist token-id) ERR-RESOURCE-NOT-FOUND)
    (asserts! (is-not-contract-address spender) ERR-INVALID-INPUT)
    (asserts! (not (is-eq tx-sender spender)) ERR-INVALID-INPUT)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    
    ;; Check owner has sufficient balance
    (let (
      (owner-balance (get-balance-or-default token-id tx-sender))
    )
      (asserts! (>= owner-balance amount) ERR-INSUFFICIENT-BALANCE)
      
      ;; Set allowance
      (map-set spending-allowances
        { token-id: token-id, owner: tx-sender, spender: spender }
        { allowance: amount }
      )
      
      (print { 
        event: "spending-approved", 
        token-id: token-id, 
        owner: tx-sender, 
        spender: spender, 
        amount: amount 
      })
      (ok true)
    )
  )
)

;; Transfer tokens using approved allowance
(define-public (transfer-from (token-id uint) (amount uint) (owner principal) (recipient principal))
  (let (
    (current-allowance (default-to u0 (get allowance 
      (map-get? spending-allowances { token-id: token-id, owner: owner, spender: tx-sender }))))
    (owner-balance (get-balance-or-default token-id owner))
    (recipient-balance (get-balance-or-default token-id recipient))
  )
    (try! (check-contract-active))
    (try! (check-compliance-status token-id))
    
    ;; Input validation
    (asserts! (is-not-contract-address recipient) ERR-INVALID-INPUT)
    (asserts! (not (is-eq owner recipient)) ERR-INVALID-INPUT)
    (asserts! (>= current-allowance amount) ERR-UNAUTHORIZED)
    (asserts! (>= owner-balance amount) ERR-INSUFFICIENT-BALANCE)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    
    ;; Update allowance
    (map-set spending-allowances
      { token-id: token-id, owner: owner, spender: tx-sender }
      { allowance: (- current-allowance amount) }
    )
    
    ;; Update owner balance
    (map-set token-balances
      { token-id: token-id, owner: owner }
      { balance: (- owner-balance amount) }
    )
    
    ;; Update recipient balance
    (map-set token-balances
      { token-id: token-id, owner: recipient }
      { balance: (+ recipient-balance amount) }
    )
    
    (print { 
      event: "transfer-from-executed", 
      token-id: token-id, 
      amount: amount, 
      owner: owner, 
      recipient: recipient 
    })
    (ok true)
  )
)

;; RESEARCH LICENSING FUNCTIONS
;; Create research access license
(define-public (create-license
    (token-id uint)
    (licensee principal)
    (access-type (string-ascii 32))
    (duration-blocks uint)
    (terms (string-ascii 512))
    (royalty-percentage uint)
  )
  (let (
    (license-id (+ (* token-id u1000000) stacks-block-height))
  )
    ;; Input validation
    (asserts! (is-not-contract-address licensee) ERR-INVALID-INPUT)
    (asserts! (and (> (len access-type) u0) (<= (len access-type) u32)) ERR-INVALID-INPUT)
    (asserts! (and (> (len terms) u0) (<= (len terms) u512)) ERR-INVALID-INPUT)
    (asserts! (is-resource-custodian token-id tx-sender) ERR-UNAUTHORIZED)
    (asserts! (does-resource-exist token-id) ERR-RESOURCE-NOT-FOUND)
    (asserts! (<= royalty-percentage max-royalty-basis-points) ERR-INVALID-ROYALTY-RATE)
    (asserts! (>= duration-blocks min-license-duration-blocks) ERR-INVALID-LICENSE-PARAMS)
    (try! (check-compliance-status token-id))
    
    (map-set license-agreements
      { license-id: license-id }
      {
        resource-id: token-id,
        licensee: licensee,
        access-type: access-type,
        start-block: stacks-block-height,
        end-block: (+ stacks-block-height duration-blocks),
        terms: terms,
        royalty-percentage: royalty-percentage,
        is-active: true
      }
    )
    
    (print { 
      event: "license-created", 
      license-id: license-id, 
      token-id: token-id, 
      licensee: licensee 
    })
    (ok license-id)
  )
)

;; Revoke research license
(define-public (revoke-license (license-id uint))
  (begin
    ;; Validate license exists
    (asserts! (does-license-exist license-id) ERR-INVALID-LICENSE-PARAMS)
    
    (match (map-get? license-agreements { license-id: license-id })
      license-data
      (begin
        (asserts! (is-resource-custodian (get resource-id license-data) tx-sender) ERR-UNAUTHORIZED)
        
        (map-set license-agreements
          { license-id: license-id }
          (merge license-data { is-active: false })
        )
        
        (print { event: "license-revoked", license-id: license-id })
        (ok true)
      )
      ERR-INVALID-LICENSE-PARAMS
    )
  )
)

;; COMPLIANCE & REGULATORY FUNCTIONS
;; Update compliance status
(define-public (update-compliance
    (token-id uint)
    (nagoya-compliant bool)
    (cbd-compliant bool)
    (ethics-approved bool)
    (benefit-sharing-active bool)
  )
  (begin
    (asserts! (is-resource-custodian token-id tx-sender) ERR-UNAUTHORIZED)
    (asserts! (does-resource-exist token-id) ERR-RESOURCE-NOT-FOUND)
    
    ;; Record compliance details
    (map-set compliance-records
      { token-id: token-id }
      {
        nagoya-compliant: nagoya-compliant,
        cbd-compliant: cbd-compliant,
        ethics-approved: ethics-approved,
        benefit-sharing-active: benefit-sharing-active,
        last-verified: stacks-block-height
      }
    )
    
    ;; Update overall compliance status
    (let ((is-fully-compliant (and nagoya-compliant 
           (and cbd-compliant 
           (and ethics-approved benefit-sharing-active)))))
      (match (map-get? genetic-resources { token-id: token-id })
        resource-data
        (map-set genetic-resources
          { token-id: token-id }
          (merge resource-data { is-compliant: is-fully-compliant })
        )
        false
      )
    )
    
    (print { 
      event: "compliance-updated", 
      token-id: token-id, 
      is-compliant: (and nagoya-compliant 
        (and cbd-compliant 
        (and ethics-approved benefit-sharing-active)))
    })
    (ok true)
  )
)

;; Configure benefit-sharing recipient
(define-public (set-benefit-recipient (token-id uint) (beneficiary principal) (share-percentage uint))
  (begin
    ;; Input validation
    (asserts! (is-not-contract-address beneficiary) ERR-INVALID-INPUT)
    (asserts! (is-resource-custodian token-id tx-sender) ERR-UNAUTHORIZED)
    (asserts! (<= share-percentage max-royalty-basis-points) ERR-INVALID-ROYALTY-RATE)
    
    (map-set benefit-recipients
      { token-id: token-id, beneficiary: beneficiary }
      { share-percentage: share-percentage }
    )
    
    (print { 
      event: "benefit-recipient-set", 
      token-id: token-id, 
      beneficiary: beneficiary, 
      share-percentage: share-percentage 
    })
    (ok true)
  )
)

;; ADMINISTRATIVE FUNCTIONS
(define-public (pause-contract)
  (begin
    (asserts! (is-contract-owner) ERR-ADMIN-ONLY)
    (var-set is-contract-active false)
    (print { event: "contract-paused" })
    (ok true)
  )
)

(define-public (unpause-contract)
  (begin
    (asserts! (is-contract-owner) ERR-ADMIN-ONLY)
    (var-set is-contract-active true)
    (print { event: "contract-unpaused" })
    (ok true)
  )
)

(define-public (set-global-compliance-enforcement (enforce bool))
  (begin
    (asserts! (is-contract-owner) ERR-ADMIN-ONLY)
    (var-set is-compliance-enforced-globally enforce)
    (print { event: "compliance-enforcement-updated", enforce: enforce })
    (ok true)
  )
)

;; READ-ONLY FUNCTIONS
(define-read-only (get-resource-details (token-id uint))
  (map-get? genetic-resources { token-id: token-id })
)

(define-read-only (get-balance (token-id uint) (owner principal))
  (get-balance-or-default token-id owner)
)

(define-read-only (get-allowance (token-id uint) (owner principal) (spender principal))
  (default-to u0 (get allowance 
    (map-get? spending-allowances { token-id: token-id, owner: owner, spender: spender })))
)

(define-read-only (get-license-details (license-id uint))
  (map-get? license-agreements { license-id: license-id })
)

(define-read-only (get-compliance-record (token-id uint))
  (map-get? compliance-records { token-id: token-id })
)

(define-read-only (get-benefit-share (token-id uint) (beneficiary principal))
  (map-get? benefit-recipients { token-id: token-id, beneficiary: beneficiary })
)

(define-read-only (get-next-token-id)
  (var-get next-token-id)
)

(define-read-only (get-total-supply)
  (var-get total-resources-tokenized)
)

(define-read-only (is-active)
  (var-get is-contract-active)
)

(define-read-only (is-compliance-enforced)
  (var-get is-compliance-enforced-globally)
)

;; Check if license is currently valid
(define-read-only (is-license-valid (license-id uint))
  (match (map-get? license-agreements { license-id: license-id })
    license-data
    (and 
      (get is-active license-data)
      (< stacks-block-height (get end-block license-data))
    )
    false
  )
)

;; Check resource compliance status
(define-read-only (is-resource-compliant (token-id uint))
  (match (map-get? genetic-resources { token-id: token-id })
    resource-data (get is-compliant resource-data)
    false
  )
)

;; Get comprehensive resource summary
(define-read-only (get-resource-summary (token-id uint))
  (match (map-get? genetic-resources { token-id: token-id })
    resource-data
    (some {
      token-id: token-id,
      custodian: (get custodian resource-data),
      common-name: (get common-name resource-data),
      is-compliant: (get is-compliant resource-data),
      circulating-supply: (get circulating-supply resource-data),
      max-supply: (get max-supply resource-data)
    })
    none
  )
)