;; title: weather-oracle
;; version: 1.0.0
;; summary: Community-driven weather forecasting network with token rewards
;; description: Aggregate data from personal weather stations, run distributed weather prediction models, reward accurate weather data contributors, verify forecast accuracy, and provide API access for weather data

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_STATION_NOT_FOUND (err u101))
(define-constant ERR_INVALID_DATA (err u102))
(define-constant ERR_FORECAST_NOT_FOUND (err u103))
(define-constant ERR_INSUFFICIENT_BALANCE (err u104))
(define-constant ERR_INVALID_LOCATION (err u105))
(define-constant ERR_STATION_INACTIVE (err u106))

(define-constant BASE_REWARD u20)
(define-constant ACCURACY_MULTIPLIER u2)
(define-constant MIN_TEMPERATURE -500) ;; -50.0C in tenths
(define-constant MAX_TEMPERATURE 600)  ;; 60.0C in tenths
(define-constant MAX_HUMIDITY u100)
(define-constant MAX_WIND_SPEED u2000) ;; 200.0 mph in tenths
(define-constant FORECAST_DURATION_HOURS u168) ;; 7 days

;; data vars
(define-data-var total-stations uint u0)
(define-data-var total-observations uint u0)
(define-data-var total-forecasts uint u0)
(define-data-var reward-pool uint u1000000)
(define-data-var next-station-id uint u1)
(define-data-var next-observation-id uint u1)
(define-data-var next-forecast-id uint u1)

;; data maps
(define-map weather-stations
    { station-id: uint }
    {
        owner: principal,
        station-name: (string-ascii 50),
        latitude: int,
        longitude: int,
        altitude: uint,
        is-active: bool,
        registration-time: uint,
        total-observations: uint,
        accuracy-score: uint,
        last-update: uint
    }
)

(define-map weather-observations
    { observation-id: uint }
    {
        station-id: uint,
        timestamp: uint,
        temperature: int,     ;; in tenths of degrees Celsius
        humidity: uint,       ;; percentage
        pressure: uint,       ;; in hectopascals
        wind-speed: uint,     ;; in tenths of mph
        wind-direction: uint, ;; degrees 0-360
        precipitation: uint,  ;; in hundredths of mm
        data-quality: uint,   ;; 0-100 quality score
        verified: bool
    }
)

(define-map weather-forecasts
    { forecast-id: uint }
    {
        station-id: uint,
        forecast-time: uint,
        target-time: uint,
        predicted-temp: int,
        predicted-humidity: uint,
        predicted-precipitation: uint,
        confidence: uint,
        accuracy-verified: bool,
        actual-accuracy: uint
    }
)

(define-map station-rewards
    { owner: principal }
    {
        total-earned: uint,
        pending-rewards: uint,
        accuracy-bonus: uint,
        last-claim: uint
    }
)

(define-map location-coverage
    { lat-zone: int, lng-zone: int }
    { station-count: uint, coverage-bonus: uint }
)

(define-map forecast-verification
    { forecast-id: uint }
    {
        verification-time: uint,
        actual-temp: int,
        actual-humidity: uint,
        actual-precipitation: uint,
        accuracy-score: uint
    }
)

;; public functions

;; Register a new weather station
(define-public (register-station (station-name (string-ascii 50)) (latitude int) (longitude int) (altitude uint))
    (let
        (
            (station-id (var-get next-station-id))
        )
        (asserts! (and (>= latitude -900000) (<= latitude 900000)) ERR_INVALID_LOCATION)
        (asserts! (and (>= longitude -1800000) (<= longitude 1800000)) ERR_INVALID_LOCATION)
        
        ;; Register station
        (map-set weather-stations
            { station-id: station-id }
            {
                owner: tx-sender,
                station-name: station-name,
                latitude: latitude,
                longitude: longitude,
                altitude: altitude,
                is-active: true,
                registration-time: stacks-block-height,
                total-observations: u0,
                accuracy-score: u100,
                last-update: u0
            }
        )
        
        ;; Initialize rewards
        (map-set station-rewards
            { owner: tx-sender }
            {
                total-earned: u0,
                pending-rewards: u0,
                accuracy-bonus: u0,
                last-claim: u0
            }
        )
        
        ;; Update location coverage
        (update-coverage-bonus latitude longitude)
        
        ;; Update global counters
        (var-set total-stations (+ (var-get total-stations) u1))
        (var-set next-station-id (+ station-id u1))
        
        (ok station-id)
    )
)

;; Submit weather observation
(define-public (submit-observation (station-id uint) (temperature int) (humidity uint) (pressure uint) (wind-speed uint) (wind-direction uint) (precipitation uint))
    (let
        (
            (station (unwrap! (map-get? weather-stations { station-id: station-id }) ERR_STATION_NOT_FOUND))
            (observation-id (var-get next-observation-id))
            (quality-score (calculate-data-quality temperature humidity pressure wind-speed precipitation))
        )
        (asserts! (is-eq (get owner station) tx-sender) ERR_UNAUTHORIZED)
        (asserts! (get is-active station) ERR_STATION_INACTIVE)
        (asserts! (>= quality-score u70) ERR_INVALID_DATA)
        
        ;; Store observation
        (map-set weather-observations
            { observation-id: observation-id }
            {
                station-id: station-id,
                timestamp: stacks-block-height,
                temperature: temperature,
                humidity: humidity,
                pressure: pressure,
                wind-speed: wind-speed,
                wind-direction: wind-direction,
                precipitation: precipitation,
                data-quality: quality-score,
                verified: true
            }
        )
        
        ;; Update station statistics
        (map-set weather-stations
            { station-id: station-id }
            (merge station {
                total-observations: (+ (get total-observations station) u1),
                last-update: stacks-block-height,
                accuracy-score: (update-accuracy-score (get accuracy-score station) quality-score)
            })
        )
        
        ;; Calculate and award rewards
        (award-observation-reward (get owner station) quality-score)
        
        ;; Update global counters
        (var-set total-observations (+ (var-get total-observations) u1))
        (var-set next-observation-id (+ observation-id u1))
        
        (ok observation-id)
    )
)

;; Submit weather forecast
(define-public (submit-forecast (station-id uint) (target-time uint) (predicted-temp int) (predicted-humidity uint) (predicted-precipitation uint) (confidence uint))
    (let
        (
            (station (unwrap! (map-get? weather-stations { station-id: station-id }) ERR_STATION_NOT_FOUND))
            (forecast-id (var-get next-forecast-id))
        )
        (asserts! (is-eq (get owner station) tx-sender) ERR_UNAUTHORIZED)
        (asserts! (<= confidence u100) ERR_INVALID_DATA)
        (asserts! (> target-time stacks-block-height) ERR_INVALID_DATA)
        
        ;; Store forecast
        (map-set weather-forecasts
            { forecast-id: forecast-id }
            {
                station-id: station-id,
                forecast-time: stacks-block-height,
                target-time: target-time,
                predicted-temp: predicted-temp,
                predicted-humidity: predicted-humidity,
                predicted-precipitation: predicted-precipitation,
                confidence: confidence,
                accuracy-verified: false,
                actual-accuracy: u0
            }
        )
        
        ;; Update global counters
        (var-set total-forecasts (+ (var-get total-forecasts) u1))
        (var-set next-forecast-id (+ forecast-id u1))
        
        (ok forecast-id)
    )
)

;; Verify forecast accuracy
(define-public (verify-forecast (forecast-id uint) (actual-temp int) (actual-humidity uint) (actual-precipitation uint))
    (let
        (
            (forecast (unwrap! (map-get? weather-forecasts { forecast-id: forecast-id }) ERR_FORECAST_NOT_FOUND))
            (station (unwrap! (map-get? weather-stations { station-id: (get station-id forecast) }) ERR_STATION_NOT_FOUND))
            (accuracy (calculate-forecast-accuracy forecast actual-temp actual-humidity actual-precipitation))
        )
        (asserts! (>= stacks-block-height (get target-time forecast)) ERR_UNAUTHORIZED)
        (asserts! (not (get accuracy-verified forecast)) ERR_UNAUTHORIZED)
        
        ;; Store verification data
        (map-set forecast-verification
            { forecast-id: forecast-id }
            {
                verification-time: stacks-block-height,
                actual-temp: actual-temp,
                actual-humidity: actual-humidity,
                actual-precipitation: actual-precipitation,
                accuracy-score: accuracy
            }
        )
        
        ;; Update forecast with accuracy
        (map-set weather-forecasts
            { forecast-id: forecast-id }
            (merge forecast {
                accuracy-verified: true,
                actual-accuracy: accuracy
            })
        )
        
        ;; Award accuracy bonus if forecast was good
        (if (>= accuracy u80)
            (award-forecast-accuracy-bonus (get owner station) accuracy)
            (ok u0)
        )
    )
)

;; Claim accumulated rewards
(define-public (claim-rewards)
    (let
        (
            (rewards (unwrap! (map-get? station-rewards { owner: tx-sender }) ERR_UNAUTHORIZED))
            (claimable (get pending-rewards rewards))
        )
        (asserts! (> claimable u0) ERR_INSUFFICIENT_BALANCE)
        (asserts! (<= claimable (var-get reward-pool)) ERR_INSUFFICIENT_BALANCE)
        
        ;; Update rewards record
        (map-set station-rewards
            { owner: tx-sender }
            (merge rewards {
                total-earned: (+ (get total-earned rewards) claimable),
                pending-rewards: u0,
                last-claim: stacks-block-height
            })
        )
        
        ;; Update reward pool
        (var-set reward-pool (- (var-get reward-pool) claimable))
        
        (ok claimable)
    )
)

;; Toggle station active status
(define-public (toggle-station-status (station-id uint))
    (let
        (
            (station (unwrap! (map-get? weather-stations { station-id: station-id }) ERR_STATION_NOT_FOUND))
        )
        (asserts! (is-eq (get owner station) tx-sender) ERR_UNAUTHORIZED)
        
        (map-set weather-stations
            { station-id: station-id }
            (merge station { is-active: (not (get is-active station)) })
        )
        
        (ok (not (get is-active station)))
    )
)

;; read only functions

;; Get station information
(define-read-only (get-station (station-id uint))
    (map-get? weather-stations { station-id: station-id })
)

;; Get observation data
(define-read-only (get-observation (observation-id uint))
    (map-get? weather-observations { observation-id: observation-id })
)

;; Get forecast data
(define-read-only (get-forecast (forecast-id uint))
    (map-get? weather-forecasts { forecast-id: forecast-id })
)

;; Get user rewards
(define-read-only (get-rewards (owner principal))
    (map-get? station-rewards { owner: owner })
)

;; Get network statistics
(define-read-only (get-network-stats)
    {
        total-stations: (var-get total-stations),
        total-observations: (var-get total-observations),
        total-forecasts: (var-get total-forecasts),
        reward-pool: (var-get reward-pool)
    }
)

;; Get forecast verification
(define-read-only (get-forecast-verification (forecast-id uint))
    (map-get? forecast-verification { forecast-id: forecast-id })
)

;; Check if station is active
(define-read-only (is-station-active (station-id uint))
    (match (map-get? weather-stations { station-id: station-id })
        station (get is-active station)
        false
    )
)

;; private functions

;; Calculate data quality score
(define-private (calculate-data-quality (temp int) (humidity uint) (pressure uint) (wind uint) (precip uint))
    (let
        (
            (temp-valid (and (>= temp MIN_TEMPERATURE) (<= temp MAX_TEMPERATURE)))
            (humidity-valid (<= humidity MAX_HUMIDITY))
            (pressure-valid (and (>= pressure u8000) (<= pressure u12000)))
            (wind-valid (<= wind MAX_WIND_SPEED))
            (precip-valid (<= precip u10000))
        )
        (+ u50 
           (if temp-valid u10 u0)
           (if humidity-valid u10 u0)
           (if pressure-valid u10 u0)
           (if wind-valid u10 u0)
           (if precip-valid u10 u0)
        )
    )
)

;; Update accuracy score with exponential moving average
(define-private (update-accuracy-score (current uint) (new uint))
    (+ (/ (* current u8) u10) (/ (* new u2) u10))
)

;; Award observation rewards
(define-private (award-observation-reward (owner principal) (quality uint))
    (let
        (
            (current-rewards (default-to {
                total-earned: u0,
                pending-rewards: u0,
                accuracy-bonus: u0,
                last-claim: u0
            } (map-get? station-rewards { owner: owner })))
            (base-reward (* BASE_REWARD (/ quality u100)))
        )
        (map-set station-rewards
            { owner: owner }
            (merge current-rewards {
                pending-rewards: (+ (get pending-rewards current-rewards) base-reward)
            })
        )
    )
)

;; Award forecast accuracy bonus
(define-private (award-forecast-accuracy-bonus (owner principal) (accuracy uint))
    (let
        (
            (current-rewards (default-to {
                total-earned: u0,
                pending-rewards: u0,
                accuracy-bonus: u0,
                last-claim: u0
            } (map-get? station-rewards { owner: owner })))
            (bonus (* ACCURACY_MULTIPLIER (/ accuracy u10)))
        )
        (map-set station-rewards
            { owner: owner }
            (merge current-rewards {
                pending-rewards: (+ (get pending-rewards current-rewards) bonus),
                accuracy-bonus: (+ (get accuracy-bonus current-rewards) bonus)
            })
        )
        (ok bonus)
    )
)

;; Calculate forecast accuracy
(define-private (calculate-forecast-accuracy (forecast { station-id: uint, forecast-time: uint, target-time: uint, predicted-temp: int, predicted-humidity: uint, predicted-precipitation: uint, confidence: uint, accuracy-verified: bool, actual-accuracy: uint }) (actual-temp int) (actual-humidity uint) (actual-precipitation uint))
    (let
        (
            (temp-diff (if (>= (get predicted-temp forecast) actual-temp)
                         (- (get predicted-temp forecast) actual-temp)
                         (- actual-temp (get predicted-temp forecast))))
            (humidity-diff (if (>= (get predicted-humidity forecast) actual-humidity)
                             (- (get predicted-humidity forecast) actual-humidity)
                             (- actual-humidity (get predicted-humidity forecast))))
            (precip-diff (if (>= (get predicted-precipitation forecast) actual-precipitation)
                           (- (get predicted-precipitation forecast) actual-precipitation)
                           (- actual-precipitation (get predicted-precipitation forecast))))
            (temp-accuracy (if (<= temp-diff 20) u100 (- u100 (/ (to-uint temp-diff) u2))))
            (humidity-accuracy (if (<= humidity-diff u10) u100 (- u100 humidity-diff)))
            (precip-accuracy (if (<= precip-diff u100) u100 (- u100 (/ precip-diff u10))))
        )
        (/ (+ temp-accuracy humidity-accuracy precip-accuracy) u3)
    )
)

;; Update coverage bonus for location
(define-private (update-coverage-bonus (lat int) (lng int))
    (let
        (
            (lat-zone (/ lat 10000))
            (lng-zone (/ lng 10000))
            (current-coverage (default-to { station-count: u0, coverage-bonus: u1 }
                                         (map-get? location-coverage { lat-zone: lat-zone, lng-zone: lng-zone })))
        )
        (map-set location-coverage
            { lat-zone: lat-zone, lng-zone: lng-zone }
            {
                station-count: (+ (get station-count current-coverage) u1),
                coverage-bonus: (if (< (get station-count current-coverage) u3) u2 u1)
            }
        )
    )
)
