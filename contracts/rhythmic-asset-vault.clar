;; Rhythmic Asset Network
;;
;; Enables decentralized management of audio intellectual property rights
;; Facilitates registration, ownership transfer, and collaborative curation
;; Engineered with Clarity for transparent and immutable audio asset governance

;; ------------------------------------------------------------
;; Core System Error Constants
;; ------------------------------------------------------------
(define-constant ERR-INVALID-OWNER (err u305))
(define-constant ERR-UNAUTHORIZED-ACCESS (err u306))
(define-constant ERR-ADMIN-PRIVILEGE-REQUIRED (err u307))
(define-constant ERR-FORBIDDEN-OPERATION (err u308))
(define-constant ERR-RESOURCE-NOT-FOUND (err u301))
(define-constant ERR-RESOURCE-ALREADY-EXISTS (err u302))
(define-constant ERR-INVALID-PARAMETER (err u303))
(define-constant ERR-DURATION-OUT_OF_BOUNDS (err u304))
(define-constant VAULT-ADMIN tx-sender)

;; ------------------------------------------------------------
;; Protocol State Variables  
;; ------------------------------------------------------------
(define-data-var total-audio-assets uint u0)
(define-data-var total-curated-groups uint u0)

;; ------------------------------------------------------------
;; Audio Asset Registry Structure
;; ------------------------------------------------------------
(define-map audio-asset-ledger
    {asset-index: uint}
    {
        title: (string-ascii 64),
        artist: (string-ascii 32),
        owner: principal,
        duration-in-seconds: uint,
        block-registered: uint,
        genre: (string-ascii 32),
        metadata-tags: (list 8 (string-ascii 24))
    }
)

;; Access control for audio assets
(define-map asset-access-control
    {asset-index: uint, authorized-user: principal}
    {has-access: bool}
)

;; User collection management
(define-map user-collection-metadata
    {owner: principal, collection-index: uint}
    {
        collection-name: (string-ascii 64),
        description: (string-ascii 128),
        created-at-block: uint,
        last-modified-block: uint,
        asset-count: uint,
        is-public: bool
    }
)

;; Collection counter for users
(define-map user-collection-counter
    {owner: principal}
    {most-recent-collection: uint}
)

;; Asset-to-collection mapping
(define-map collection-asset-registry
    {collection-owner: principal, collection-index: uint, asset-index: uint}
    {
        added-at-block: uint,
        position-in-collection: uint
    }
)

;; User rating and review system
(define-map asset-review-ledger
    {asset-index: uint, reviewer: principal}
    {
        rating: uint,
        review-text: (optional (string-ascii 256)),
        last-updated-block: uint,
        first-review-block: uint
    }
)

;; Aggregated review statistics
(define-map asset-review-stats
    {asset-index: uint}
    {
        total-reviews: uint,
        last-review-block: uint
    }
)

;; Access grant tracking
(define-map access-grant-history
    {asset-index: uint, grantor: principal, grantee: principal}
    {
        granted-at-block: uint,
        revoked-at-block: uint,
        currently-active: bool
    }
)

;; ------------------------------------------------------------
;; Collaborative Group Management
;; ------------------------------------------------------------
(define-map collaborative-group-registry
    {group-index: uint}
    {
        group-title: (string-ascii 64),
        group-description: (string-ascii 256),
        group-founder: principal,
        musical-style: (string-ascii 32),
        established-block: uint,
        updated-block: uint,
        total-assets: uint,
        allows-collaboration: bool
    }
)

;; Group membership tracking
(define-map group-membership-ledger
    {group-index: uint, member: principal}
    {
        is-active-member: bool,
        joined-at-block: uint,
        is-group-founder: bool
    }
)

;; Assets within collaborative groups
(define-map group-asset-registry
    {group-index: uint, asset-index: uint}
    {
        added-by-member: principal,
        inclusion-block: uint
    }
)

;; ------------------------------------------------------------
;; Internal Validation Functions
;; ------------------------------------------------------------

;; Verifies asset existence in registry
(define-private (verify-asset-exists (asset-index uint))
    (is-some (map-get? audio-asset-ledger {asset-index: asset-index}))
)

;; Confirms ownership rights for asset
(define-private (verify-asset-ownership (asset-index uint) (claimant principal))
    (match (map-get? audio-asset-ledger {asset-index: asset-index})
        asset-record (is-eq (get owner asset-record) claimant)
        false
    )
)

;; Retrieves asset duration safely
(define-private (fetch-asset-duration (asset-index uint))
    (default-to u0 
        (get duration-in-seconds 
            (map-get? audio-asset-ledger {asset-index: asset-index})
        )
    )
)

;; Validates metadata tag format
(define-private (validate-metadata-tag (tag (string-ascii 24)))
    (and 
        (> (len tag) u0)
        (<= (len tag) u24)
    )
)

;; Validates complete metadata tag list
(define-private (validate-metadata-tags (tags (list 8 (string-ascii 24))))
    (and
        (> (len tags) u0)
        (<= (len tags) u8)
        (is-eq (len (filter validate-metadata-tag tags)) (len tags))
    )
)

;; Gets user's latest collection ID
(define-private (fetch-latest-collection-id (user principal))
    (get most-recent-collection (default-to {most-recent-collection: u0} 
        (map-get? user-collection-counter {owner: user})))
)

;; Prepares asset data for batch operations
(define-private (prepare-asset-data (asset-index uint))
    {asset-index: asset-index}
)

;; Batch integration for group assets
(define-private (integrate-asset-to-group (asset-data {asset-index: uint}))
    (let
        ((asset-index (get asset-index asset-data)))
        (and 
            (verify-asset-exists asset-index)
            (map-insert group-asset-registry
                {group-index: (var-get total-curated-groups), asset-index: asset-index}
                {
                    added-by-member: tx-sender,
                    inclusion-block: block-height
                }
            )
        )
    )
)

;; ------------------------------------------------------------
;; Public Asset Management Functions
;; ------------------------------------------------------------

;; Creates new audio asset entry in vault
(define-public (create-audio-asset 
        (title (string-ascii 64))
        (artist (string-ascii 32))
        (duration-in-seconds uint)
        (genre (string-ascii 32))
        (metadata-tags (list 8 (string-ascii 24)))
    )
    (let
        ((next-asset-index (+ (var-get total-audio-assets) u1)))

        ;; Parameter validation
        (asserts! (and (> (len title) u0) (<= (len title) u64)) ERR-INVALID-PARAMETER)
        (asserts! (and (> (len artist) u0) (<= (len artist) u32)) ERR-INVALID-PARAMETER)
        (asserts! (and (> duration-in-seconds u0) (< duration-in-seconds u10000)) ERR-DURATION-OUT_OF_BOUNDS)
        (asserts! (and (> (len genre) u0) (<= (len genre) u32)) ERR-INVALID-PARAMETER)
        (asserts! (validate-metadata-tags metadata-tags) ERR-INVALID-PARAMETER)

        ;; Register new audio asset
        (map-insert audio-asset-ledger
            {asset-index: next-asset-index}
            {
                title: title,
                artist: artist,
                owner: tx-sender,
                duration-in-seconds: duration-in-seconds,
                block-registered: block-height,
                genre: genre,
                metadata-tags: metadata-tags
            }
        )

        ;; Set initial access permissions
        (map-insert asset-access-control
            {asset-index: next-asset-index, authorized-user: tx-sender}
            {has-access: true}
        )

        ;; Increment total count
        (var-set total-audio-assets next-asset-index)
        (ok next-asset-index)
    )
)

;; Removes audio asset from vault registry
(define-public (remove-audio-asset (asset-index uint))
    (let
        ((asset-record (unwrap! (map-get? audio-asset-ledger {asset-index: asset-index}) ERR-RESOURCE-NOT-FOUND)))

        ;; Authorization check
        (asserts! (verify-asset-exists asset-index) ERR-RESOURCE-NOT-FOUND)
        (asserts! (is-eq (get owner asset-record) tx-sender) ERR-INVALID-OWNER)

        ;; Clean up asset data
        (map-delete audio-asset-ledger {asset-index: asset-index})
        (map-delete asset-access-control {asset-index: asset-index, authorized-user: tx-sender})
        (ok true)
    )
)

;; Modifies existing asset metadata
(define-public (modify-asset-metadata 
        (asset-index uint) 
        (updated-title (string-ascii 64)) 
        (updated-duration uint) 
        (updated-genre (string-ascii 32)) 
        (updated-tags (list 8 (string-ascii 24)))
    )
    (let
        ((asset-record (unwrap! (map-get? audio-asset-ledger {asset-index: asset-index}) ERR-RESOURCE-NOT-FOUND)))

        ;; Authorization and validation
        (asserts! (verify-asset-exists asset-index) ERR-RESOURCE-NOT-FOUND)
        (asserts! (is-eq (get owner asset-record) tx-sender) ERR-INVALID-OWNER)
        (asserts! (and (> (len updated-title) u0) (<= (len updated-title) u64)) ERR-INVALID-PARAMETER)
        (asserts! (and (> updated-duration u0) (< updated-duration u10000)) ERR-DURATION-OUT_OF_BOUNDS)
        (asserts! (and (> (len updated-genre) u0) (<= (len updated-genre) u32)) ERR-INVALID-PARAMETER)
        (asserts! (validate-metadata-tags updated-tags) ERR-INVALID-PARAMETER)

        ;; Apply updates to asset record
        (map-set audio-asset-ledger
            {asset-index: asset-index}
            (merge asset-record {
                title: updated-title,
                duration-in-seconds: updated-duration,
                genre: updated-genre,
                metadata-tags: updated-tags
            })
        )
        (ok true)
    )
)

;; Transfers asset ownership to different principal
(define-public (transfer-asset-ownership (asset-index uint) (new-owner principal))
    (let
        ((asset-record (unwrap! (map-get? audio-asset-ledger {asset-index: asset-index}) ERR-RESOURCE-NOT-FOUND)))

        ;; Authorization check
        (asserts! (verify-asset-exists asset-index) ERR-RESOURCE-NOT-FOUND)
        (asserts! (is-eq (get owner asset-record) tx-sender) ERR-INVALID-OWNER)

        ;; Execute ownership transfer
        (map-set audio-asset-ledger
            {asset-index: asset-index}
            (merge asset-record {owner: new-owner})
        )
        (ok true)
    )
)

;; ------------------------------------------------------------
;; Access Control Management
;; ------------------------------------------------------------

;; Authorizes user access to specific asset
(define-public (authorize-asset-access 
        (asset-index uint)
        (target-user principal)
    )
    (let
        ((asset-record (unwrap! (map-get? audio-asset-ledger {asset-index: asset-index}) ERR-RESOURCE-NOT-FOUND)))

        ;; Authorization validation
        (asserts! (verify-asset-exists asset-index) ERR-RESOURCE-NOT-FOUND)
        (asserts! (is-eq (get owner asset-record) tx-sender) ERR-INVALID-OWNER)
        (asserts! (not (is-eq tx-sender target-user)) ERR-INVALID-PARAMETER)

        ;; Check for existing authorization
        (asserts! (is-none (map-get? asset-access-control {asset-index: asset-index, authorized-user: target-user})) 
                 ERR-RESOURCE-ALREADY-EXISTS)

        ;; Grant access authorization
        (map-insert asset-access-control
            {asset-index: asset-index, authorized-user: target-user}
            {has-access: true}
        )

        ;; Log authorization event
        (map-insert access-grant-history
            {asset-index: asset-index, grantor: tx-sender, grantee: target-user}
            {
                granted-at-block: block-height,
                revoked-at-block: u0,
                currently-active: true
            }
        )

        (ok true)
    )
)

;; Revokes previously granted access authorization
(define-public (revoke-asset-access 
        (asset-index uint)
        (target-user principal)
    )
    (let
        ((asset-record (unwrap! (map-get? audio-asset-ledger {asset-index: asset-index}) ERR-RESOURCE-NOT-FOUND))
         (grant-record (unwrap! (map-get? access-grant-history {asset-index: asset-index, grantor: tx-sender, grantee: target-user}) ERR-RESOURCE-NOT-FOUND)))

        ;; Authorization validation
        (asserts! (verify-asset-exists asset-index) ERR-RESOURCE-NOT-FOUND)
        (asserts! (is-eq (get owner asset-record) tx-sender) ERR-INVALID-OWNER)
        (asserts! (get currently-active grant-record) ERR-UNAUTHORIZED-ACCESS)

        (ok true)
    )
)

;; ------------------------------------------------------------
;; Personal Collection Management
;; ------------------------------------------------------------

;; Includes asset in user's personal collection
(define-public (include-asset-in-collection 
        (collection-index uint)
        (asset-index uint)
    )
    (let
        ((collection-record (unwrap! (map-get? user-collection-metadata {owner: tx-sender, collection-index: collection-index}) ERR-RESOURCE-NOT-FOUND))
         (asset-record (unwrap! (map-get? audio-asset-ledger {asset-index: asset-index}) ERR-RESOURCE-NOT-FOUND))
         (user-access (default-to {has-access: false} (map-get? asset-access-control {asset-index: asset-index, authorized-user: tx-sender}))))

        ;; Validation checks
        (asserts! (verify-asset-exists asset-index) ERR-RESOURCE-NOT-FOUND)
        (asserts! (or 
                    (is-eq (get owner asset-record) tx-sender)
                    (get has-access user-access)
                  ) 
                ERR-UNAUTHORIZED-ACCESS)

        ;; Prevent duplicate entries
        (asserts! (is-none (map-get? collection-asset-registry {collection-owner: tx-sender, collection-index: collection-index, asset-index: asset-index})) 
                 ERR-RESOURCE-ALREADY-EXISTS)

        (ok true)
    )
)

;; ------------------------------------------------------------
;; Review and Rating System
;; ------------------------------------------------------------

;; Records user evaluation for audio asset
(define-public (record-asset-evaluation 
        (asset-index uint)
        (rating-score uint)
        (review-commentary (optional (string-ascii 256)))
    )
    (let
        ((asset-record (unwrap! (map-get? audio-asset-ledger {asset-index: asset-index}) ERR-RESOURCE-NOT-FOUND))
         (user-access (default-to {has-access: false} (map-get? asset-access-control {asset-index: asset-index, authorized-user: tx-sender})))
         (previous-review (map-get? asset-review-ledger {asset-index: asset-index, reviewer: tx-sender})))

        ;; Access and parameter validation
        (asserts! (verify-asset-exists asset-index) ERR-RESOURCE-NOT-FOUND)
        (asserts! (or 
                    (is-eq (get owner asset-record) tx-sender)
                    (get has-access user-access)
                  ) 
                ERR-UNAUTHORIZED-ACCESS)
        (asserts! (and (>= rating-score u1) (<= rating-score u5)) ERR-INVALID-PARAMETER)

        ;; Commentary validation when provided
        (if (is-some review-commentary)
            (asserts! (and 
                        (> (len (default-to "" review-commentary)) u0) 
                        (<= (len (default-to "" review-commentary)) u256)
                      ) 
                    ERR-INVALID-PARAMETER)
            true
        )

        ;; Handle review creation or update
        (if (is-some previous-review)
            ;; Update existing review
            (map-set asset-review-ledger
                {asset-index: asset-index, reviewer: tx-sender}
                {
                    rating: rating-score,
                    review-text: review-commentary,
                    last-updated-block: block-height,
                    first-review-block: (get first-review-block (unwrap! previous-review ERR-RESOURCE-NOT-FOUND))
                }
            )
            ;; Create new review entry
            (map-insert asset-review-ledger
                {asset-index: asset-index, reviewer: tx-sender}
                {
                    rating: rating-score,
                    review-text: review-commentary,
                    last-updated-block: block-height,
                    first-review-block: block-height
                }
            )
        )

        ;; Update aggregated statistics
        (match (map-get? asset-review-stats {asset-index: asset-index})
            current-stats (map-set asset-review-stats
                {asset-index: asset-index}
                (merge current-stats {
                    total-reviews: (if (is-some previous-review) 
                                  (get total-reviews current-stats) 
                                  (+ (get total-reviews current-stats) u1)),
                    last-review-block: block-height
                })
            )
            (map-insert asset-review-stats
                {asset-index: asset-index}
                {
                    total-reviews: u1,
                    last-review-block: block-height
                }
            )
        )

        (ok true)
    )
)

;; ------------------------------------------------------------
;; Collaborative Group Operations
;; ------------------------------------------------------------

;; Establishes new collaborative audio group
(define-public (establish-collaborative-group
        (group-title (string-ascii 64))
        (group-description (string-ascii 256))
        (musical-style (string-ascii 32))
        (initial-asset-list (list 20 uint))
        (collaboration-enabled bool)
    )
    (let
        ((next-group-index (+ (var-get total-curated-groups) u1))
         (validated-assets (filter verify-asset-exists initial-asset-list)))

        ;; Input parameter validation
        (asserts! (and (> (len group-title) u0) (<= (len group-title) u64)) ERR-INVALID-PARAMETER)
        (asserts! (and (> (len group-description) u0) (<= (len group-description) u256)) ERR-INVALID-PARAMETER)
        (asserts! (and (> (len musical-style) u0) (<= (len musical-style) u32)) ERR-INVALID-PARAMETER)

        ;; Register group founder membership
        (map-insert group-membership-ledger
            {group-index: next-group-index, member: tx-sender}
            {
                is-active-member: true,
                joined-at-block: block-height,
                is-group-founder: true
            }
        )

        ;; Process validated assets for group inclusion
        (map integrate-asset-to-group (map prepare-asset-data validated-assets))

        ;; Update total group counter
        (var-set total-curated-groups next-group-index)

        (ok next-group-index)
    )
)

