;; Digital Pet Registry NFT Smart Contract
;; A comprehensive blockchain-based pet registration system that tokenizes pet ownership
;; as Non-Fungible Tokens (NFTs), enabling secure ownership tracking, medical record
;; management, and verified pet identity on the Stacks blockchain.

;; NFT DEFINITION
(define-non-fungible-token digital-pet-registry uint)

;; ERROR CONSTANTS
(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-INVALID-TOKEN-OWNER (err u101))
(define-constant ERR-PET-TOKEN-NOT-FOUND (err u102))
(define-constant ERR-PET-ALREADY-REGISTERED (err u103))
(define-constant ERR-INVALID-PET-INFORMATION (err u104))
(define-constant ERR-OWNERSHIP-TRANSFER-FAILED (err u105))
(define-constant ERR-PET-REGISTRATION-FAILED (err u106))
(define-constant ERR-MEDICAL-RECORD-UPDATE-FAILED (err u107))
(define-constant ERR-INVALID-MICROCHIP-FORMAT (err u108))
(define-constant ERR-CONTRACT-ALREADY-INITIALIZED (err u109))
(define-constant ERR-INVALID-PRINCIPAL (err u110))
(define-constant ERR-INVALID-AGE (err u111))
(define-constant ERR-INVALID-TIMESTAMP (err u112))
(define-constant ERR-INVALID-URI-FORMAT (err u113))
(define-constant ERR-INVALID-STRING-LENGTH (err u114))

;; CONTRACT CONSTANTS
(define-constant contract-administrator tx-sender)
(define-constant max-pets-per-query u10)
(define-constant minimum-name-length u1)
(define-constant minimum-breed-length u1)
(define-constant minimum-microchip-length u5)
(define-constant maximum-age-allowed u50)
(define-constant maximum-string-length u1000)

;; STATE VARIABLES
(define-data-var current-token-identifier uint u0)
(define-data-var registry-metadata-uri (string-ascii 256) "")
(define-data-var contract-initialization-status bool false)
(define-data-var total-registered-pets uint u0)

;; DATA STRUCTURES
;; Core pet identity and characteristics
(define-map pet-identity-records
  uint
  {
    pet-name: (string-ascii 50),
    breed-type: (string-ascii 50),
    current-age: uint,
    coat-color: (string-ascii 30),
    pet-description: (string-ascii 200),
    profile-image-uri: (string-ascii 256),
    birth-timestamp: uint,
    microchip-identifier: (string-ascii 20),
    vaccination-status: bool,
    sterilization-status: bool,
    registration-timestamp: uint
  }
)

;; Veterinary and health information
(define-map veterinary-health-records
  uint
  {
    last-examination-date: uint,
    attending-veterinarian: (string-ascii 100),
    medical-history-notes: (string-ascii 500),
    emergency-contact-information: (string-ascii 100),
    health-status: (string-ascii 50),
    special-medical-needs: (string-ascii 200)
  }
)

;; Token metadata management
(define-map token-metadata-uris uint (string-ascii 256))

;; Microchip to token mapping for quick lookups
(define-map microchip-to-token-map (string-ascii 20) uint)

;; Pet ownership history tracking
(define-map ownership-history-log
  uint
  {
    previous-owner: (optional principal),
    current-owner: principal,
    transfer-timestamp: uint,
    transfer-reason: (string-ascii 100)
  }
)

;; READ-ONLY FUNCTIONS
;; Get the current highest token ID in the registry
(define-read-only (get-current-token-identifier)
  (var-get current-token-identifier)
)

;; Get total number of registered pets
(define-read-only (get-total-registered-pets)
  (var-get total-registered-pets)
)

;; Retrieve metadata URI for a specific pet token
(define-read-only (get-pet-token-metadata-uri (pet-token-id uint))
  (ok (map-get? token-metadata-uris pet-token-id))
)

;; Get the registry contract metadata URI
(define-read-only (get-registry-metadata-uri)
  (ok (var-get registry-metadata-uri))
)

;; Retrieve complete pet identity information
(define-read-only (get-pet-identity-record (pet-token-id uint))
  (map-get? pet-identity-records pet-token-id)
)

;; Get veterinary health records for a pet
(define-read-only (get-veterinary-health-record (pet-token-id uint))
  (map-get? veterinary-health-records pet-token-id)
)

;; Get ownership history for a pet
(define-read-only (get-ownership-history (pet-token-id uint))
  (map-get? ownership-history-log pet-token-id)
)

;; Find the current owner of a specific pet
(define-read-only (get-pet-current-owner (pet-token-id uint))
  (ok (nft-get-owner? digital-pet-registry pet-token-id))
)

;; Check if a pet token exists in the registry
(define-read-only (check-pet-token-exists (pet-token-id uint))
  (is-some (nft-get-owner? digital-pet-registry pet-token-id))
)

;; Find pet by microchip identifier
(define-read-only (get-pet-by-microchip (microchip-identifier (string-ascii 20)))
  (map-get? microchip-to-token-map microchip-identifier)
)

;; Get contract initialization status
(define-read-only (get-contract-initialization-status)
  (var-get contract-initialization-status)
)

;; Verify if an address is the contract administrator
(define-read-only (verify-contract-administrator (address-to-check principal))
  (is-eq address-to-check contract-administrator)
)

;; PRIVATE HELPER FUNCTIONS
;; Validate pet information before registration
(define-private (validate-pet-registration-data 
  (pet-name (string-ascii 50))
  (breed-type (string-ascii 50))
  (microchip-identifier (string-ascii 20))
)
  (and 
    (>= (len pet-name) minimum-name-length)
    (>= (len breed-type) minimum-breed-length)
    (>= (len microchip-identifier) minimum-microchip-length)
  )
)

;; Validate principal address
(define-private (validate-principal (address principal))
  (not (is-eq address 'SP000000000000000000002Q6VF78))
)

;; Validate age input
(define-private (validate-age (age uint))
  (<= age maximum-age-allowed)
)

;; Validate timestamp
(define-private (validate-timestamp (timestamp uint))
  (<= timestamp stacks-block-height)
)

;; Validate string length
(define-private (validate-string-length (input-string (string-ascii 500)))
  (<= (len input-string) maximum-string-length)
)

;; Validate URI format (basic check)
(define-private (validate-uri-format (uri (string-ascii 256)))
  (and 
    (> (len uri) u0)
    (<= (len uri) u256)
  )
)

;; Generate next available token ID
(define-private (generate-next-token-identifier)
  (let ((next-token-id (+ (var-get current-token-identifier) u1)))
    (var-set current-token-identifier next-token-id)
    next-token-id
  )
)

;; Update pet registration statistics
(define-private (increment-registered-pets-count)
  (var-set total-registered-pets (+ (var-get total-registered-pets) u1))
)

;; Record ownership transfer in history
(define-private (record-ownership-transfer 
  (pet-token-id uint) 
  (previous-owner-address (optional principal)) 
  (new-owner-address principal)
  (transfer-reason-text (string-ascii 100))
)
  (begin
    ;; Validate inputs
    (asserts! (validate-principal new-owner-address) ERR-INVALID-PRINCIPAL)
    (asserts! (<= (len transfer-reason-text) u100) ERR-INVALID-STRING-LENGTH)
    
    (map-set ownership-history-log pet-token-id {
      previous-owner: previous-owner-address,
      current-owner: new-owner-address,
      transfer-timestamp: stacks-block-height,
      transfer-reason: transfer-reason-text
    })
    
    (ok true)
  )
)

;; PUBLIC FUNCTIONS
;; Register a new pet in the digital registry
(define-public (register-new-pet 
  (new-pet-owner principal)
  (pet-name (string-ascii 50))
  (breed-type (string-ascii 50))
  (current-age uint)
  (coat-color (string-ascii 30))
  (pet-description (string-ascii 200))
  (profile-image-uri (string-ascii 256))
  (birth-timestamp uint)
  (microchip-identifier (string-ascii 20))
  (vaccination-status bool)
  (sterilization-status bool)
)
  (let ((new-pet-token-id (generate-next-token-identifier)))
    (begin
      ;; Validate all inputs
      (asserts! (validate-principal new-pet-owner) ERR-INVALID-PRINCIPAL)
      (asserts! (validate-pet-registration-data pet-name breed-type microchip-identifier) 
                ERR-INVALID-PET-INFORMATION)
      (asserts! (validate-age current-age) ERR-INVALID-AGE)
      (asserts! (<= (len coat-color) u30) ERR-INVALID-STRING-LENGTH)
      (asserts! (<= (len pet-description) u200) ERR-INVALID-STRING-LENGTH)
      (asserts! (validate-uri-format profile-image-uri) ERR-INVALID-URI-FORMAT)
      (asserts! (validate-timestamp birth-timestamp) ERR-INVALID-TIMESTAMP)
      
      ;; Check microchip is not already registered
      (asserts! (is-none (map-get? microchip-to-token-map microchip-identifier)) 
                ERR-PET-ALREADY-REGISTERED)
      
      ;; Attempt to mint the pet NFT
      (match (nft-mint? digital-pet-registry new-pet-token-id new-pet-owner)
        mint-success (begin
          ;; Store comprehensive pet identity record
          (map-set pet-identity-records new-pet-token-id {
            pet-name: pet-name,
            breed-type: breed-type,
            current-age: current-age,
            coat-color: coat-color,
            pet-description: pet-description,
            profile-image-uri: profile-image-uri,
            birth-timestamp: birth-timestamp,
            microchip-identifier: microchip-identifier,
            vaccination-status: vaccination-status,
            sterilization-status: sterilization-status,
            registration-timestamp: stacks-block-height
          })
          
          ;; Set token metadata URI
          (map-set token-metadata-uris new-pet-token-id profile-image-uri)
          
          ;; Create microchip mapping
          (map-set microchip-to-token-map microchip-identifier new-pet-token-id)
          
          ;; Record initial ownership
          (unwrap! (record-ownership-transfer new-pet-token-id none new-pet-owner "Initial Registration") ERR-PET-REGISTRATION-FAILED)
          
          ;; Update registry statistics
          (increment-registered-pets-count)
          
          ;; Emit registration event
          (print {
            event-type: "pet-registered",
            pet-token-id: new-pet-token-id,
            pet-owner: new-pet-owner,
            pet-name: pet-name,
            breed-type: breed-type,
            microchip-identifier: microchip-identifier
          })
          
          (ok new-pet-token-id)
        )
        mint-error ERR-PET-REGISTRATION-FAILED
      )
    )
  )
)

;; Transfer pet ownership between addresses
(define-public (transfer-pet-ownership 
  (pet-token-id uint) 
  (current-owner-address principal) 
  (new-owner-address principal)
  (transfer-reason-text (string-ascii 100))
)
  (begin
    ;; Validate inputs
    (asserts! (validate-principal current-owner-address) ERR-INVALID-PRINCIPAL)
    (asserts! (validate-principal new-owner-address) ERR-INVALID-PRINCIPAL)
    (asserts! (<= (len transfer-reason-text) u100) ERR-INVALID-STRING-LENGTH)
    
    ;; Verify pet exists in registry
    (asserts! (check-pet-token-exists pet-token-id) ERR-PET-TOKEN-NOT-FOUND)
    
    ;; Verify current owner authorization
    (asserts! (is-eq (some current-owner-address) (nft-get-owner? digital-pet-registry pet-token-id)) 
              ERR-INVALID-TOKEN-OWNER)
    
    ;; Verify transaction sender authorization
    (asserts! (or (is-eq current-owner-address tx-sender) 
                  (is-eq current-owner-address (unwrap-panic (nft-get-owner? digital-pet-registry pet-token-id)))) 
              ERR-INVALID-TOKEN-OWNER)
    
    ;; Execute ownership transfer
    (match (nft-transfer? digital-pet-registry pet-token-id current-owner-address new-owner-address)
      transfer-success (begin
        ;; Record ownership change in history
        (unwrap! (record-ownership-transfer pet-token-id (some current-owner-address) new-owner-address transfer-reason-text) ERR-OWNERSHIP-TRANSFER-FAILED)
        
        ;; Emit transfer event
        (print {
          event-type: "pet-ownership-transferred",
          pet-token-id: pet-token-id,
          previous-owner: current-owner-address,
          new-owner: new-owner-address,
          transfer-reason: transfer-reason-text
        })
        
        (ok true)
      )
      transfer-error ERR-OWNERSHIP-TRANSFER-FAILED
    )
  )
)

;; Update pet identity information (owner only)
(define-public (update-pet-identity-information 
  (pet-token-id uint)
  (pet-name (string-ascii 50))
  (breed-type (string-ascii 50))
  (current-age uint)
  (coat-color (string-ascii 30))
  (pet-description (string-ascii 200))
  (profile-image-uri (string-ascii 256))
  (vaccination-status bool)
  (sterilization-status bool)
)
  (let ((pet-owner-address (unwrap! (nft-get-owner? digital-pet-registry pet-token-id) ERR-PET-TOKEN-NOT-FOUND)))
    (begin
      ;; Verify ownership authorization
      (asserts! (is-eq tx-sender pet-owner-address) ERR-INVALID-TOKEN-OWNER)
      
      ;; Validate inputs
      (asserts! (validate-pet-registration-data pet-name breed-type "") ERR-INVALID-PET-INFORMATION)
      (asserts! (validate-age current-age) ERR-INVALID-AGE)
      (asserts! (<= (len coat-color) u30) ERR-INVALID-STRING-LENGTH)
      (asserts! (<= (len pet-description) u200) ERR-INVALID-STRING-LENGTH)
      (asserts! (validate-uri-format profile-image-uri) ERR-INVALID-URI-FORMAT)
      
      ;; Retrieve existing pet record to preserve immutable data
      (let ((existing-pet-record (unwrap! (map-get? pet-identity-records pet-token-id) ERR-PET-TOKEN-NOT-FOUND)))
        (begin
          ;; Update pet identity with preserved immutable fields
          (map-set pet-identity-records pet-token-id {
            pet-name: pet-name,
            breed-type: breed-type,
            current-age: current-age,
            coat-color: coat-color,
            pet-description: pet-description,
            profile-image-uri: profile-image-uri,
            birth-timestamp: (get birth-timestamp existing-pet-record),
            microchip-identifier: (get microchip-identifier existing-pet-record),
            vaccination-status: vaccination-status,
            sterilization-status: sterilization-status,
            registration-timestamp: (get registration-timestamp existing-pet-record)
          })
          
          ;; Update token metadata URI
          (map-set token-metadata-uris pet-token-id profile-image-uri)
          
          ;; Emit update event
          (print {
            event-type: "pet-identity-updated",
            pet-token-id: pet-token-id,
            pet-owner: pet-owner-address
          })
          
          (ok true)
        )
      )
    )
  )
)

;; Update veterinary health records (owner only)
(define-public (update-veterinary-health-records
  (pet-token-id uint)
  (last-examination-date uint)
  (attending-veterinarian (string-ascii 100))
  (medical-history-notes (string-ascii 500))
  (emergency-contact-information (string-ascii 100))
  (health-status (string-ascii 50))
  (special-medical-needs (string-ascii 200))
)
  (let ((pet-owner-address (unwrap! (nft-get-owner? digital-pet-registry pet-token-id) ERR-PET-TOKEN-NOT-FOUND)))
    (begin
      ;; Verify ownership authorization
      (asserts! (is-eq tx-sender pet-owner-address) ERR-INVALID-TOKEN-OWNER)
      
      ;; Validate inputs
      (asserts! (validate-timestamp last-examination-date) ERR-INVALID-TIMESTAMP)
      (asserts! (<= (len attending-veterinarian) u100) ERR-INVALID-STRING-LENGTH)
      (asserts! (<= (len medical-history-notes) u500) ERR-INVALID-STRING-LENGTH)
      (asserts! (<= (len emergency-contact-information) u100) ERR-INVALID-STRING-LENGTH)
      (asserts! (<= (len health-status) u50) ERR-INVALID-STRING-LENGTH)
      (asserts! (<= (len special-medical-needs) u200) ERR-INVALID-STRING-LENGTH)
      
      ;; Update veterinary health records
      (map-set veterinary-health-records pet-token-id {
        last-examination-date: last-examination-date,
        attending-veterinarian: attending-veterinarian,
        medical-history-notes: medical-history-notes,
        emergency-contact-information: emergency-contact-information,
        health-status: health-status,
        special-medical-needs: special-medical-needs
      })
      
      ;; Emit health record update event
      (print {
        event-type: "veterinary-records-updated",
        pet-token-id: pet-token-id,
        pet-owner: pet-owner-address
      })
      
      (ok true)
    )
  )
)

;; Set registry metadata URI (administrator only)
(define-public (set-registry-metadata-uri (metadata-uri (string-ascii 256)))
  (begin
    (asserts! (is-eq tx-sender contract-administrator) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (validate-uri-format metadata-uri) ERR-INVALID-URI-FORMAT)
    
    (var-set registry-metadata-uri metadata-uri)
    (print {
      event-type: "registry-metadata-uri-updated",
      metadata-uri: metadata-uri
    })
    (ok true)
  )
)

;; Set individual pet token metadata URI (owner only)
(define-public (set-pet-token-metadata-uri (pet-token-id uint) (metadata-uri (string-ascii 256)))
  (let ((pet-owner-address (unwrap! (nft-get-owner? digital-pet-registry pet-token-id) ERR-PET-TOKEN-NOT-FOUND)))
    (begin
      (asserts! (is-eq tx-sender pet-owner-address) ERR-INVALID-TOKEN-OWNER)
      (asserts! (validate-uri-format metadata-uri) ERR-INVALID-URI-FORMAT)
      
      (map-set token-metadata-uris pet-token-id metadata-uri)
      (print {
        event-type: "pet-token-metadata-uri-updated",
        pet-token-id: pet-token-id,
        metadata-uri: metadata-uri
      })
      (ok true)
    )
  )
)

;; Remove pet from registry (owner only)
(define-public (remove-pet-from-registry (pet-token-id uint))
  (let ((pet-owner-address (unwrap! (nft-get-owner? digital-pet-registry pet-token-id) ERR-PET-TOKEN-NOT-FOUND)))
    (begin
      (asserts! (is-eq tx-sender pet-owner-address) ERR-INVALID-TOKEN-OWNER)
      
      ;; Get microchip ID before burning for cleanup
      (let ((pet-record (unwrap! (map-get? pet-identity-records pet-token-id) ERR-PET-TOKEN-NOT-FOUND)))
        (begin
          ;; Burn the pet NFT
          (match (nft-burn? digital-pet-registry pet-token-id pet-owner-address)
            burn-success (begin
              ;; Clean up all associated data
              (map-delete pet-identity-records pet-token-id)
              (map-delete veterinary-health-records pet-token-id)
              (map-delete token-metadata-uris pet-token-id)
              (map-delete ownership-history-log pet-token-id)
              (map-delete microchip-to-token-map (get microchip-identifier pet-record))
              
              ;; Update registry statistics
              (var-set total-registered-pets (- (var-get total-registered-pets) u1))
              
              ;; Emit removal event
              (print {
                event-type: "pet-removed-from-registry",
                pet-token-id: pet-token-id,
                pet-owner: pet-owner-address
              })
              
              (ok true)
            )
            burn-error ERR-OWNERSHIP-TRANSFER-FAILED
          )
        )
      )
    )
  )
)

;; Initialize the pet registry contract (administrator only, one-time)
(define-public (initialize-pet-registry-contract (initial-metadata-uri (string-ascii 256)))
  (begin
    (asserts! (is-eq tx-sender contract-administrator) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-eq (var-get contract-initialization-status) false) ERR-CONTRACT-ALREADY-INITIALIZED)
    (asserts! (validate-uri-format initial-metadata-uri) ERR-INVALID-URI-FORMAT)
    
    (var-set registry-metadata-uri initial-metadata-uri)
    (var-set contract-initialization-status true)
    
    (print {
      event-type: "pet-registry-contract-initialized",
      administrator: contract-administrator,
      metadata-uri: initial-metadata-uri
    })
    
    (ok true)
  )
)