;; title: MusicDAO
;; version: 1.0.0
;; summary: Fan-driven music governance protocol
;; description: Enables collaborative playlist creation and token-weighted song ranking with automated reward distribution to creators

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-insufficient-balance (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-invalid-amount (err u105))
(define-constant err-already-voted (err u106))

;; Governance token parameters
(define-constant token-name "MusicDAO Token")
(define-constant token-symbol "MDAO")
(define-constant token-decimals u6)

;; data vars
(define-data-var total-supply uint u0)
(define-data-var song-nonce uint u0)
(define-data-var playlist-nonce uint u0)
(define-data-var reward-pool uint u0)

;; data maps

;; Token balances
(define-map token-balances principal uint)

;; Song registry
(define-map songs
    uint
    {
        creator: principal,
        title: (string-ascii 100),
        uri: (string-ascii 256),
        total-votes: uint,
        total-rewards: uint,
        created-at: uint
    }
)

;; Song votes - tracks token-weighted votes per song
(define-map song-votes
    {song-id: uint, voter: principal}
    {vote-weight: uint, voted-at: uint}
)

;; Playlist registry
(define-map playlists
    uint
    {
        creator: principal,
        name: (string-ascii 100),
        song-count: uint,
        created-at: uint
    }
)

;; Playlist songs - tracks which songs are in which playlists
(define-map playlist-songs
    {playlist-id: uint, song-id: uint}
    {added-at: uint, added-by: principal}
)

;; User voting power tracking
(define-map user-total-votes principal uint)

;; Token functions

(define-private (get-balance-internal (account principal))
    (default-to u0 (map-get? token-balances account))
)

(define-read-only (get-balance (account principal))
    (ok (get-balance-internal account))
)

(define-read-only (get-total-supply)
    (ok (var-get total-supply))
)

(define-read-only (get-name)
    (ok token-name)
)

(define-read-only (get-symbol)
    (ok token-symbol)
)

(define-read-only (get-decimals)
    (ok token-decimals)
)

(define-private (mint-tokens (recipient principal) (amount uint))
    (begin
        (map-set token-balances recipient (+ (get-balance-internal recipient) amount))
        (var-set total-supply (+ (var-get total-supply) amount))
        true
    )
)

(define-public (transfer (amount uint) (sender principal) (recipient principal))
    (let
        (
            (sender-balance (get-balance-internal sender))
        )
        (asserts! (is-eq tx-sender sender) err-unauthorized)
        (asserts! (>= sender-balance amount) err-insufficient-balance)
        (asserts! (> amount u0) err-invalid-amount)
        (map-set token-balances sender (- sender-balance amount))
        (map-set token-balances recipient (+ (get-balance-internal recipient) amount))
        (ok true)
    )
)

;; Song management functions

(define-public (register-song (title (string-ascii 100)) (uri (string-ascii 256)))
    (let
        (
            (song-id (+ (var-get song-nonce) u1))
        )
        (asserts! (> (len title) u0) err-invalid-amount)
        (asserts! (> (len uri) u0) err-invalid-amount)
        (map-set songs song-id
            {
                creator: tx-sender,
                title: title,
                uri: uri,
                total-votes: u0,
                total-rewards: u0,
                created-at: stacks-block-height
            }
        )
        (var-set song-nonce song-id)
        ;; Reward creator with tokens for registering a song
        (mint-tokens tx-sender u1000000)
        (ok song-id)
    )
)

(define-read-only (get-song (song-id uint))
    (ok (map-get? songs song-id))
)

(define-read-only (get-song-count)
    (ok (var-get song-nonce))
)

;; Voting functions

(define-public (vote-for-song (song-id uint) (vote-weight uint))
    (let
        (
            (voter-balance (get-balance-internal tx-sender))
            (song-data (unwrap! (map-get? songs song-id) err-not-found))
            (existing-vote (map-get? song-votes {song-id: song-id, voter: tx-sender}))
        )
        (asserts! (is-none existing-vote) err-already-voted)
        (asserts! (<= vote-weight voter-balance) err-insufficient-balance)
        (asserts! (> vote-weight u0) err-invalid-amount)

        ;; Record the vote
        (map-set song-votes
            {song-id: song-id, voter: tx-sender}
            {vote-weight: vote-weight, voted-at: stacks-block-height}
        )

        ;; Update song total votes
        (map-set songs song-id
            (merge song-data {total-votes: (+ (get total-votes song-data) vote-weight)})
        )

        ;; Track user's total votes
        (map-set user-total-votes
            tx-sender
            (+ (default-to u0 (map-get? user-total-votes tx-sender)) vote-weight)
        )

        (ok true)
    )
)

(define-read-only (get-song-vote (song-id uint) (voter principal))
    (ok (map-get? song-votes {song-id: song-id, voter: voter}))
)

(define-read-only (get-user-voting-power (user principal))
    (ok (get-balance-internal user))
)

;; Playlist management functions

(define-public (create-playlist (name (string-ascii 100)))
    (let
        (
            (playlist-id (+ (var-get playlist-nonce) u1))
        )
        (asserts! (> (len name) u0) err-invalid-amount)
        (map-set playlists playlist-id
            {
                creator: tx-sender,
                name: name,
                song-count: u0,
                created-at: stacks-block-height
            }
        )
        (var-set playlist-nonce playlist-id)
        (ok playlist-id)
    )
)

(define-public (add-song-to-playlist (playlist-id uint) (song-id uint))
    (let
        (
            (playlist-data (unwrap! (map-get? playlists playlist-id) err-not-found))
            (song-data (unwrap! (map-get? songs song-id) err-not-found))
            (playlist-song-key {playlist-id: playlist-id, song-id: song-id})
        )
        ;; Check if song already exists in playlist
        (asserts! (is-none (map-get? playlist-songs playlist-song-key)) err-already-exists)

        ;; Add song to playlist
        (map-set playlist-songs playlist-song-key
            {added-at: stacks-block-height, added-by: tx-sender}
        )

        ;; Update playlist song count
        (map-set playlists playlist-id
            (merge playlist-data {song-count: (+ (get song-count playlist-data) u1)})
        )

        (ok true)
    )
)

(define-read-only (get-playlist (playlist-id uint))
    (ok (map-get? playlists playlist-id))
)

(define-read-only (get-playlist-count)
    (ok (var-get playlist-nonce))
)

(define-read-only (is-song-in-playlist (playlist-id uint) (song-id uint))
    (ok (is-some (map-get? playlist-songs {playlist-id: playlist-id, song-id: song-id})))
)

;; Reward distribution functions

(define-public (fund-reward-pool (amount uint))
    (begin
        (asserts! (> amount u0) err-invalid-amount)
        (mint-tokens tx-sender amount)
        (var-set reward-pool (+ (var-get reward-pool) amount))
        (ok true)
    )
)

(define-public (distribute-rewards-to-song (song-id uint) (amount uint))
    (let
        (
            (song-data (unwrap! (map-get? songs song-id) err-not-found))
            (pool-balance (var-get reward-pool))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (>= pool-balance amount) err-insufficient-balance)
        (asserts! (> amount u0) err-invalid-amount)

        ;; Transfer rewards to creator
        (mint-tokens (get creator song-data) amount)

        ;; Update song rewards
        (map-set songs song-id
            (merge song-data {total-rewards: (+ (get total-rewards song-data) amount)})
        )

        ;; Decrease reward pool
        (var-set reward-pool (- pool-balance amount))

        (ok true)
    )
)

(define-read-only (get-reward-pool)
    (ok (var-get reward-pool))
)

;; Governance token minting for participation
(define-public (mint-governance-tokens (recipient principal) (amount uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (> amount u0) err-invalid-amount)
        (ok (mint-tokens recipient amount))
    )
)

;; Initialize contract with some tokens for the owner
(mint-tokens contract-owner u10000000000)
