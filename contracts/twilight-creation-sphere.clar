;; twilight-creation-sphere

;; ------------------------------------------------------------
;; Error Code Registry and System Constants
;; ------------------------------------------------------------
(define-constant MASTER-NODE tx-sender)
(define-constant ERR-WORK-UNAVAILABLE (err u501))
(define-constant ERR-REPLICA-EXISTS (err u502))
(define-constant ERR-INVALID-PARAMETERS (err u503))
(define-constant ERR-BOUNDARY-VIOLATION (err u504))
(define-constant ERR-AUTHENTICATION-FAILED (err u505))
(define-constant ERR-UNAUTHORIZED-ACTION (err u506))
(define-constant ERR-INSUFFICIENT-PRIVILEGES (err u507))
(define-constant ERR-FORBIDDEN-OPERATION (err u508))

;; ------------------------------------------------------------
;; State Management Variables
;; ------------------------------------------------------------
(define-data-var collection-sequence-tracker uint u0)    
(define-data-var work-registry-counter uint u0)   

;; ------------------------------------------------------------
;; Core Data Architecture - Digital Work Registry
;; ------------------------------------------------------------

;; Primary work catalog - stores comprehensive work metadata
(define-map work-catalog
    {work-id: uint}  
    {
        work-name: (string-ascii 64),           
        originator: (string-ascii 32),         
        custodian: principal,                 
        time-span: uint,                     
        birth-block: uint,                
        category: (string-ascii 32),  
        descriptors: (list 8 (string-ascii 24))    
    }
)

;; Access authorization matrix
(define-map access-grants
    {work-id: uint, authorized-user: principal}  
    {grant-status: bool}  
)

;; Compilation registry - themed work groupings
(define-map compilation-catalog
    {compilation-id: uint}  
    {
        compilation-title: (string-ascii 64),            
        summary: (string-ascii 256),       
        organizer: principal,                 
        thematic-focus: (string-ascii 32),           
        inception-block: uint,              
        modification-block: uint,                
        work-tally: uint,                  
        accepts-submissions: bool            
    }
)

;; Compilation membership tracking
(define-map compilation-members
    {compilation-id: uint, member: principal}  
    {
        membership-active: bool,      
        entry-block: uint,      
        curator-status: bool          
    }
)

;; Work-compilation relationship mapping
(define-map compilation-contents
    {compilation-id: uint, work-id: uint}  
    {
        added-by: principal,   
        inclusion-block: uint        
    }
)

;; User portfolio system
(define-map user-portfolios
    {portfolio-owner: principal, portfolio-id: uint}  
    {
        portfolio-name: (string-ascii 64),           
        portfolio-notes: (string-ascii 128),    
        genesis-block: uint,               
        revision-block: uint,               
        item-count: uint,                  
        visibility-public: bool             
    }
)

;; Portfolio contents mapping
(define-map portfolio-items
    {owner: principal, portfolio-id: uint, work-id: uint}  
    {
        added-at-block: uint,  
        sequence-number: uint          
    }
)

;; User portfolio counters
(define-map user-portfolio-trackers
    {user: principal}  
    {next-portfolio-id: uint}  
)

;; Authorization transaction log
(define-map authorization-log
    {work-id: uint, authorizer: principal, recipient: principal}  
    {
        authorization-block: uint,    
        revocation-block: uint,    
        currently-active: bool          
    }
)

;; Evaluation and rating system
(define-map work-evaluations
    {work-id: uint, evaluator: principal}  
    {
        score: uint,                         
        commentary: (optional (string-ascii 256)), 
        last-update-block: uint,                   
        initial-evaluation-block: uint                  
    }
)

;; Aggregated evaluation metrics
(define-map evaluation-statistics
    {work-id: uint}  
    {
        total-evaluations: uint,       
        most-recent-evaluation: uint       
    }
)

;; ------------------------------------------------------------
;; Internal Validation and Utility Functions
;; ------------------------------------------------------------

;; Validates work existence in registry
(define-private (work-exists-check (work-id uint))
    (is-some (map-get? work-catalog {work-id: work-id}))
)

;; Extracts work duration from registry
(define-private (fetch-work-timespan (work-id uint))
    (default-to u0 
        (get time-span 
            (map-get? work-catalog {work-id: work-id})
        )
    )
)

;; Validates individual descriptor format
(define-private (descriptor-format-valid (descriptor (string-ascii 24)))
    (and 
        (> (len descriptor) u0)
        (< (len descriptor) u25)
    )
)

;; Validates descriptor collection compliance
(define-private (validate-descriptor-set (descriptors (list 8 (string-ascii 24))))
    (and
        (> (len descriptors) u0)
        (<= (len descriptors) u8)
        (is-eq (len (filter descriptor-format-valid descriptors)) (len descriptors))
    )
)

;; Confirms custodial rights verification
(define-private (verify-custodial-rights (work-id uint) (claimed-custodian principal))
    (match (map-get? work-catalog {work-id: work-id})
        work-record (is-eq (get custodian work-record) claimed-custodian)
        false
    )
)

;; Retrieves next available portfolio identifier
(define-private (get-next-portfolio-id (user principal))
    (get next-portfolio-id (default-to {next-portfolio-id: u0} 
        (map-get? user-portfolio-trackers {user: user})))
)

;; ------------------------------------------------------------
;; Core Public Interface Functions
;; ------------------------------------------------------------

;; Creates new digital work entry in system
(define-public (create-work-entry 
        (work-name (string-ascii 64))
        (originator (string-ascii 32))
        (time-span uint)
        (category (string-ascii 32))
        (descriptors (list 8 (string-ascii 24)))
    )
    (let
        ((new-work-id (+ (var-get work-registry-counter) u1)))

        ;; Parameter validation sequence
        (asserts! (and (> (len work-name) u0) (< (len work-name) u65)) ERR-INVALID-PARAMETERS)
        (asserts! (and (> (len originator) u0) (< (len originator) u33)) ERR-INVALID-PARAMETERS)
        (asserts! (and (> time-span u0) (< time-span u10000)) ERR-BOUNDARY-VIOLATION)
        (asserts! (and (> (len category) u0) (< (len category) u33)) ERR-INVALID-PARAMETERS)
        (asserts! (validate-descriptor-set descriptors) ERR-INVALID-PARAMETERS)

        ;; Register work in primary catalog
        (map-insert work-catalog
            {work-id: new-work-id}
            {
                work-name: work-name,
                originator: originator,
                custodian: tx-sender,
                time-span: time-span,
                birth-block: block-height,
                category: category,
                descriptors: descriptors
            }
        )

        ;; Initialize creator access authorization
        (map-insert access-grants
            {work-id: new-work-id, authorized-user: tx-sender}
            {grant-status: true}
        )

        ;; Update registry counter and return work identifier
        (var-set work-registry-counter new-work-id)
        (ok new-work-id)
    )
)

;; Removes work entry from system completely
(define-public (remove-work-entry (work-id uint))
    (let
        ((work-record (unwrap! (map-get? work-catalog {work-id: work-id}) ERR-WORK-UNAVAILABLE)))

        ;; Existence and authorization validation
        (asserts! (work-exists-check work-id) ERR-WORK-UNAVAILABLE)
        (asserts! (is-eq (get custodian work-record) tx-sender) ERR-AUTHENTICATION-FAILED)

        ;; Execute work removal process
        (map-delete work-catalog {work-id: work-id})
        (map-delete access-grants {work-id: work-id, authorized-user: tx-sender})
        (ok true)
    )
)

;; Transfers custodial rights to different principal
(define-public (transfer-custodial-rights (work-id uint) (new-custodian principal))
    (let
        ((work-record (unwrap! (map-get? work-catalog {work-id: work-id}) ERR-WORK-UNAVAILABLE)))

        ;; Authorization and existence checks
        (asserts! (work-exists-check work-id) ERR-WORK-UNAVAILABLE)
        (asserts! (is-eq (get custodian work-record) tx-sender) ERR-AUTHENTICATION-FAILED)

        ;; Execute custodianship transfer
        (map-set work-catalog
            {work-id: work-id}
            (merge work-record {custodian: new-custodian})
        )
        (ok true)
    )
)

;; Updates work metadata information
(define-public (modify-work-metadata 
        (work-id uint) 
        (updated-name (string-ascii 64)) 
        (updated-timespan uint) 
        (updated-category (string-ascii 32)) 
        (updated-descriptors (list 8 (string-ascii 24)))
    )
    (let
        ((work-record (unwrap! (map-get? work-catalog {work-id: work-id}) ERR-WORK-UNAVAILABLE)))

        ;; Authorization and validation checks
        (asserts! (work-exists-check work-id) ERR-WORK-UNAVAILABLE)
        (asserts! (is-eq (get custodian work-record) tx-sender) ERR-AUTHENTICATION-FAILED)
        (asserts! (and (> (len updated-name) u0) (< (len updated-name) u65)) ERR-INVALID-PARAMETERS)
        (asserts! (and (> updated-timespan u0) (< updated-timespan u10000)) ERR-BOUNDARY-VIOLATION)
        (asserts! (and (> (len updated-category) u0) (< (len updated-category) u33)) ERR-INVALID-PARAMETERS)
        (asserts! (validate-descriptor-set updated-descriptors) ERR-INVALID-PARAMETERS)

        ;; Apply metadata updates
        (map-set work-catalog
            {work-id: work-id}
            (merge work-record {
                work-name: updated-name,
                time-span: updated-timespan,
                category: updated-category,
                descriptors: updated-descriptors
            })
        )
        (ok true)
    )
)

;; Establishes access authorization for work
(define-public (establish-work-authorization 
        (work-id uint)
        (authorized-user principal)
    )
    (let
        ((work-record (unwrap! (map-get? work-catalog {work-id: work-id}) ERR-WORK-UNAVAILABLE)))

        ;; Authorization validation sequence
        (asserts! (work-exists-check work-id) ERR-WORK-UNAVAILABLE)
        (asserts! (is-eq (get custodian work-record) tx-sender) ERR-AUTHENTICATION-FAILED)
        (asserts! (not (is-eq tx-sender authorized-user)) ERR-INVALID-PARAMETERS)

        ;; Prevent duplicate authorization
        (asserts! (is-none (map-get? access-grants {work-id: work-id, authorized-user: authorized-user})) 
                 ERR-REPLICA-EXISTS)

        ;; Create authorization record
        (map-insert access-grants
            {work-id: work-id, authorized-user: authorized-user}
            {grant-status: true}
        )

        ;; Log authorization transaction
        (map-insert authorization-log
            {work-id: work-id, authorizer: tx-sender, recipient: authorized-user}
            {
                authorization-block: block-height,
                revocation-block: u0,
                currently-active: true
            }
        )

        (ok true)
    )
)

;; Revokes previously granted work authorization
(define-public (revoke-work-authorization 
        (work-id uint)
        (authorized-user principal)
    )
    (let
        ((work-record (unwrap! (map-get? work-catalog {work-id: work-id}) ERR-WORK-UNAVAILABLE))
         (auth-record (unwrap! (map-get? authorization-log {work-id: work-id, authorizer: tx-sender, recipient: authorized-user}) ERR-WORK-UNAVAILABLE)))

        ;; Authorization validation checks
        (asserts! (work-exists-check work-id) ERR-WORK-UNAVAILABLE)
        (asserts! (is-eq (get custodian work-record) tx-sender) ERR-AUTHENTICATION-FAILED)
        (asserts! (get currently-active auth-record) ERR-UNAUTHORIZED-ACTION)

        (ok true)
    )
)

;; Adds work to user's personal portfolio
(define-public (include-in-user-portfolio 
        (portfolio-id uint)
        (work-id uint)
    )
    (let
        ((portfolio-record (unwrap! (map-get? user-portfolios {portfolio-owner: tx-sender, portfolio-id: portfolio-id}) ERR-WORK-UNAVAILABLE))
         (work-record (unwrap! (map-get? work-catalog {work-id: work-id}) ERR-WORK-UNAVAILABLE))
         (auth-status (default-to {grant-status: false} (map-get? access-grants {work-id: work-id, authorized-user: tx-sender}))))

        ;; Comprehensive validation checks
        (asserts! (work-exists-check work-id) ERR-WORK-UNAVAILABLE)
        (asserts! (or 
                    (is-eq (get custodian work-record) tx-sender)
                    (get grant-status auth-status)
                  ) 
                ERR-UNAUTHORIZED-ACTION)

        ;; Prevent duplicate entries
        (asserts! (is-none (map-get? portfolio-items {owner: tx-sender, portfolio-id: portfolio-id, work-id: work-id})) 
                 ERR-REPLICA-EXISTS)

        (ok true)
    )
)


;; ------------------------------------------------------------
;; Read-Only Query Functions
;; ------------------------------------------------------------

;; Retrieves complete work information
(define-read-only (get-work-details (work-id uint))
    (map-get? work-catalog {work-id: work-id})
)

;; Checks authorization status for work access
(define-read-only (check-work-access (work-id uint) (user principal))
    (default-to {grant-status: false} 
        (map-get? access-grants {work-id: work-id, authorized-user: user}))
)

;; Retrieves current work registry counter
(define-read-only (get-total-works-registered)
    (var-get work-registry-counter)
)

;; Fetches user portfolio information
(define-read-only (get-user-portfolio-info (user principal) (portfolio-id uint))
    (map-get? user-portfolios {portfolio-owner: user, portfolio-id: portfolio-id})
)

;; Gets evaluation statistics for work
(define-read-only (get-work-evaluation-stats (work-id uint))
    (map-get? evaluation-statistics {work-id: work-id})
)

