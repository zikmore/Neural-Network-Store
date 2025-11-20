;; DECENTRALIZED AI MODEL MARKETPLACE CONTRACT
;; A comprehensive marketplace for AI model access management with secure swapping,
;; fee distribution, and decentralized ownership. Users can register AI models,
;; purchase access rights, and seamlessly switch between different models
;; while maintaining transparent pricing and revenue sharing.

;; SECTION 1: CONTRACT CONFIGURATION & CONSTANTS

;; Core contract authorization and deployment settings
(define-constant ContractDeployer tx-sender)
(define-constant MaximumFeeBasisPoints u1000)
(define-constant MinimumModelCost u100000)
(define-constant MaximumBatchOperations u10)
(define-constant PlatformFeePercentageDefault u250)

;; SECTION 2: ERROR DEFINITIONS

;; Authorization and access control errors
(define-constant ERR-UNAUTHORIZED-USER-ACCESS (err u100))
(define-constant ERR-MODEL-NOT-FOUND-IN-REGISTRY (err u101))
(define-constant ERR-INSUFFICIENT-USER-FUNDS (err u102))
(define-constant ERR-INVALID-TRANSACTION-AMOUNT (err u103))
(define-constant ERR-MODEL-ALREADY-REGISTERED (err u104))
(define-constant ERR-CANNOT-SWAP-IDENTICAL-MODEL (err u105))
(define-constant ERR-MARKETPLACE-OPERATIONS-SUSPENDED (err u106))
(define-constant ERR-INVALID-MODEL-IDENTIFIER-FORMAT (err u107))
(define-constant ERR-MODEL-CURRENTLY-INACTIVE (err u108))
(define-constant ERR-BATCH-OPERATION-LIMIT-EXCEEDED (err u109))
(define-constant ERR-INSUFFICIENT-USER-BALANCE-FOR-WITHDRAWAL (err u110))
(define-constant ERR-ONLY-MODEL-OWNER-AUTHORIZED (err u111))
(define-constant ERR-FEE-PERCENTAGE-EXCEEDS-MAXIMUM (err u112))
(define-constant ERR-INVALID-INPUT-DATA-PROVIDED (err u113))

;; SECTION 3: GLOBAL STATE VARIABLES

;; Marketplace operational status and configuration
(define-data-var MarketplaceSuspensionStatus bool false)
(define-data-var CurrentAvailableModelIdentifier uint u1)
(define-data-var PlatformFeePercentageConfiguration uint PlatformFeePercentageDefault)
(define-data-var AccumulatedPlatformRevenue uint u0)
(define-data-var TotalProcessedTransactions uint u0)

;; SECTION 4: DATA STRUCTURES & MAPS

;; AI Model registry with comprehensive metadata and performance tracking
(define-map AIModelRegistry
  { ModelIdentifier: uint }
  {
    ModelName: (string-ascii 50),
    ModelDescription: (string-ascii 200),
    AccessCostPerSwap: uint,
    ModelOwnerPrincipal: principal,
    IsCurrentlyActive: bool,
    TotalSwapTransactions: uint,
    CreationBlockHeight: uint,
    LastUpdatedBlockHeight: uint,
    TotalRevenueEarned: uint
  }
)

;; User account financial balances and transaction history
(define-map UserMarketplaceBalances
  { UserPrincipal: principal }
  { 
    AvailableBalance: uint,
    TotalDepositedAmount: uint,
    TotalSpentAmount: uint,
    LastTransactionBlockHeight: uint
  }
)

;; Current active model assignments and swap history for users
(define-map UserActiveModelAssignments
  { UserPrincipal: principal }
  { 
    CurrentlyAssignedModelId: uint,
    AssignmentTimestamp: uint,
    PreviousModelId: (optional uint)
  }
)

;; Model access permissions and purchase transaction tracking
(define-map UserModelAccessPermissions
  { UserPrincipal: principal, ModelIdentifier: uint }
  { 
    HasValidAccess: bool,
    InitialPurchaseBlockHeight: uint,
    LastAccessBlockHeight: uint,
    TotalSwapsToThisModel: uint
  }
)

;; Model performance analytics and usage statistics
(define-map ModelUsageAnalytics
  { ModelIdentifier: uint }
  {
    UniqueUsersCount: uint,
    TotalRevenueGenerated: uint,
    AverageDailySwaps: uint,
    LastSwapTimestamp: uint
  }
)

;; SECTION 5: READ-ONLY QUERY FUNCTIONS

;; Retrieve complete model information
(define-read-only (GetAIModelDetails (ModelIdentifier uint))
  (map-get? AIModelRegistry { ModelIdentifier: ModelIdentifier })
)

;; Retrieve user available balance
(define-read-only (GetUserAvailableBalance (UserPrincipal principal))
  (default-to u0 
    (get AvailableBalance 
      (map-get? UserMarketplaceBalances { UserPrincipal: UserPrincipal })))
)

;; Retrieve user total deposits
(define-read-only (GetUserTotalDeposits (UserPrincipal principal))
  (default-to u0 
    (get TotalDepositedAmount 
      (map-get? UserMarketplaceBalances { UserPrincipal: UserPrincipal })))
)

;; Retrieve currently assigned model for user
(define-read-only (GetUserAssignedModel (UserPrincipal principal))
  (get CurrentlyAssignedModelId 
    (map-get? UserActiveModelAssignments { UserPrincipal: UserPrincipal }))
)

;; Check if user has valid access to specific model
(define-read-only (CheckModelAccessPermission (UserPrincipal principal) (ModelIdentifier uint))
  (default-to false 
    (get HasValidAccess 
      (map-get? UserModelAccessPermissions 
        { UserPrincipal: UserPrincipal, ModelIdentifier: ModelIdentifier })))
)

;; Retrieve current platform fee configuration
(define-read-only (GetCurrentPlatformFeePercentage)
  (var-get PlatformFeePercentageConfiguration)
)

;; Check if marketplace is currently suspended
(define-read-only (IsMarketplaceCurrentlySuspended)
  (var-get MarketplaceSuspensionStatus)
)

;; Get next available model identifier
(define-read-only (GetNextAvailableModelIdentifier)
  (var-get CurrentAvailableModelIdentifier)
)

;; Calculate platform fee for transaction
(define-read-only (CalculatePlatformFeeAmount (TransactionAmount uint))
  (/ (* TransactionAmount (var-get PlatformFeePercentageConfiguration)) u10000)
)

;; Retrieve comprehensive marketplace statistics
(define-read-only (GetMarketplaceStatistics)
  {
    TotalPlatformRevenue: (var-get AccumulatedPlatformRevenue),
    TotalTransactionsProcessed: (var-get TotalProcessedTransactions),
    ActiveModelsCount: (- (var-get CurrentAvailableModelIdentifier) u1),
    IsMarketplaceSuspended: (var-get MarketplaceSuspensionStatus)
  }
)

;; Retrieve model analytics and performance data
(define-read-only (GetModelAnalyticsData (ModelIdentifier uint))
  (map-get? ModelUsageAnalytics { ModelIdentifier: ModelIdentifier })
)

;; SECTION 6: PRIVATE UTILITY FUNCTIONS

;; Verify if contract deployer is calling function
(define-private (IsContractDeployerCalling)
  (is-eq tx-sender ContractDeployer)
)

;; Validate model exists and is currently active
(define-private (ValidateModelExistsAndIsActive (ModelIdentifier uint))
  (match (map-get? AIModelRegistry { ModelIdentifier: ModelIdentifier })
    ModelData (get IsCurrentlyActive ModelData)
    false
  )
)

;; Retrieve model owner principal
(define-private (GetModelOwnerPrincipal (ModelIdentifier uint))
  (get ModelOwnerPrincipal 
    (unwrap-panic (map-get? AIModelRegistry { ModelIdentifier: ModelIdentifier })))
)

;; Increment transaction counter
(define-private (IncrementTransactionCounter)
  (var-set TotalProcessedTransactions 
    (+ (var-get TotalProcessedTransactions) u1))
)

;; Update user balance record with transaction details
(define-private (UpdateUserBalanceRecord (UserPrincipal principal) (NewAvailableBalance uint) (SpentAmount uint))
  (let
    (
      (ExistingBalanceData (default-to 
        { AvailableBalance: u0, TotalDepositedAmount: u0, TotalSpentAmount: u0, LastTransactionBlockHeight: u0 }
        (map-get? UserMarketplaceBalances { UserPrincipal: UserPrincipal })))
    )
    (map-set UserMarketplaceBalances
      { UserPrincipal: UserPrincipal }
      (merge ExistingBalanceData {
        AvailableBalance: NewAvailableBalance,
        TotalSpentAmount: (+ (get TotalSpentAmount ExistingBalanceData) SpentAmount),
        LastTransactionBlockHeight: stacks-block-height
      })
    )
  )
)

;; Validate string input constraints
(define-private (ValidateStringInputLength (InputString (string-ascii 50)))
  (and (> (len InputString) u0) (<= (len InputString) u50))
)

;; Validate description input constraints
(define-private (ValidateDescriptionInputLength (InputDescription (string-ascii 200)))
  (and (> (len InputDescription) u0) (<= (len InputDescription) u200))
)

;; Validate model identifier is valid and within range
(define-private (ValidateModelIdentifierInRange (ModelId uint))
  (and (> ModelId u0) (< ModelId (var-get CurrentAvailableModelIdentifier)))
)

;; SECTION 7: ADMINISTRATIVE CONTROL FUNCTIONS

;; Suspend all marketplace operations
(define-public (SuspendMarketplaceOperations)
  (begin
    (asserts! (IsContractDeployerCalling) ERR-UNAUTHORIZED-USER-ACCESS)
    (var-set MarketplaceSuspensionStatus true)
    (ok true)
  )
)

;; Resume all marketplace operations
(define-public (ResumeMarketplaceOperations)
  (begin
    (asserts! (IsContractDeployerCalling) ERR-UNAUTHORIZED-USER-ACCESS)
    (var-set MarketplaceSuspensionStatus false)
    (ok true)
  )
)

;; Update platform fee percentage
(define-public (UpdatePlatformFeePercentage (NewFeePercentage uint))
  (begin
    (asserts! (IsContractDeployerCalling) ERR-UNAUTHORIZED-USER-ACCESS)
    (asserts! (<= NewFeePercentage MaximumFeeBasisPoints) ERR-FEE-PERCENTAGE-EXCEEDS-MAXIMUM)
    (var-set PlatformFeePercentageConfiguration NewFeePercentage)
    (ok true)
  )
)

;; Withdraw accumulated platform revenue
(define-public (WithdrawAccumulatedPlatformRevenue (WithdrawalAmount uint))
  (let
    (
      (CurrentPlatformRevenue (var-get AccumulatedPlatformRevenue))
    )
    (asserts! (IsContractDeployerCalling) ERR-UNAUTHORIZED-USER-ACCESS)
    (asserts! (<= WithdrawalAmount CurrentPlatformRevenue) ERR-INSUFFICIENT-USER-FUNDS)
    
    (var-set AccumulatedPlatformRevenue (- CurrentPlatformRevenue WithdrawalAmount))
    (try! (as-contract (stx-transfer? WithdrawalAmount tx-sender ContractDeployer)))
    (ok WithdrawalAmount)
  )
)

;; SECTION 8: MODEL LIFECYCLE MANAGEMENT FUNCTIONS

;; Register new AI model to marketplace
(define-public (RegisterNewAIModel 
    (ModelName (string-ascii 50)) 
    (ModelDescription (string-ascii 200)) 
    (AccessCostPerSwap uint))
  (let
    (
      (NewModelIdentifier (var-get CurrentAvailableModelIdentifier))
      (ValidatedName ModelName)
      (ValidatedDescription ModelDescription)
    )
    (asserts! (not (var-get MarketplaceSuspensionStatus)) ERR-MARKETPLACE-OPERATIONS-SUSPENDED)
    (asserts! (>= AccessCostPerSwap MinimumModelCost) ERR-INVALID-TRANSACTION-AMOUNT)
    (asserts! (ValidateStringInputLength ModelName) ERR-INVALID-INPUT-DATA-PROVIDED)
    (asserts! (ValidateDescriptionInputLength ModelDescription) ERR-INVALID-INPUT-DATA-PROVIDED)
    
    ;; Register the new AI model with validated inputs
    (map-set AIModelRegistry
      { ModelIdentifier: NewModelIdentifier }
      {
        ModelName: ValidatedName,
        ModelDescription: ValidatedDescription,
        AccessCostPerSwap: AccessCostPerSwap,
        ModelOwnerPrincipal: tx-sender,
        IsCurrentlyActive: true,
        TotalSwapTransactions: u0,
        CreationBlockHeight: stacks-block-height,
        LastUpdatedBlockHeight: stacks-block-height,
        TotalRevenueEarned: u0
      }
    )
    
    ;; Initialize analytics for the model
    (map-set ModelUsageAnalytics
      { ModelIdentifier: NewModelIdentifier }
      {
        UniqueUsersCount: u0,
        TotalRevenueGenerated: u0,
        AverageDailySwaps: u0,
        LastSwapTimestamp: stacks-block-height
      }
    )
    
    (var-set CurrentAvailableModelIdentifier (+ NewModelIdentifier u1))
    (ok NewModelIdentifier)
  )
)

;; Update existing AI model configuration
(define-public (UpdateExistingAIModel 
    (ModelIdentifier uint) 
    (UpdatedModelName (string-ascii 50)) 
    (UpdatedModelDescription (string-ascii 200)) 
    (UpdatedAccessCost uint) 
    (UpdatedActiveStatus bool))
  (let
    (
      (ValidatedModelId ModelIdentifier)
      (ExistingModelData (unwrap! (map-get? AIModelRegistry { ModelIdentifier: ValidatedModelId }) ERR-MODEL-NOT-FOUND-IN-REGISTRY))
      (ValidatedName UpdatedModelName)
      (ValidatedDescription UpdatedModelDescription)
    )
    (asserts! (not (var-get MarketplaceSuspensionStatus)) ERR-MARKETPLACE-OPERATIONS-SUSPENDED)
    (asserts! (ValidateModelIdentifierInRange ModelIdentifier) ERR-INVALID-MODEL-IDENTIFIER-FORMAT)
    (asserts! (is-eq tx-sender (get ModelOwnerPrincipal ExistingModelData)) ERR-ONLY-MODEL-OWNER-AUTHORIZED)
    (asserts! (>= UpdatedAccessCost MinimumModelCost) ERR-INVALID-TRANSACTION-AMOUNT)
    (asserts! (ValidateStringInputLength UpdatedModelName) ERR-INVALID-INPUT-DATA-PROVIDED)
    (asserts! (ValidateDescriptionInputLength UpdatedModelDescription) ERR-INVALID-INPUT-DATA-PROVIDED)
    
    (map-set AIModelRegistry
      { ModelIdentifier: ValidatedModelId }
      (merge ExistingModelData {
        ModelName: ValidatedName,
        ModelDescription: ValidatedDescription,
        AccessCostPerSwap: UpdatedAccessCost,
        IsCurrentlyActive: UpdatedActiveStatus,
        LastUpdatedBlockHeight: stacks-block-height
      })
    )
    
    (ok true)
  )
)

;; SECTION 9: USER FINANCIAL OPERATIONS

;; Deposit STX funds to marketplace account
(define-public (DepositFundsToMarketplace (DepositAmount uint))
  (let
    (
      (CurrentUserBalance (GetUserAvailableBalance tx-sender))
      (ExistingBalanceRecord (default-to 
        { AvailableBalance: u0, TotalDepositedAmount: u0, TotalSpentAmount: u0, LastTransactionBlockHeight: u0 }
        (map-get? UserMarketplaceBalances { UserPrincipal: tx-sender })))
      (NewAvailableBalance (+ CurrentUserBalance DepositAmount))
      (NewTotalDeposited (+ (get TotalDepositedAmount ExistingBalanceRecord) DepositAmount))
    )
    (asserts! (not (var-get MarketplaceSuspensionStatus)) ERR-MARKETPLACE-OPERATIONS-SUSPENDED)
    (asserts! (> DepositAmount u0) ERR-INVALID-TRANSACTION-AMOUNT)
    
    ;; Transfer STX from user to contract
    (try! (stx-transfer? DepositAmount tx-sender (as-contract tx-sender)))
    
    ;; Update user balance record
    (map-set UserMarketplaceBalances
      { UserPrincipal: tx-sender }
      (merge ExistingBalanceRecord {
        AvailableBalance: NewAvailableBalance,
        TotalDepositedAmount: NewTotalDeposited,
        LastTransactionBlockHeight: stacks-block-height
      })
    )
    
    (ok NewAvailableBalance)
  )
)

;; Withdraw STX funds from marketplace account
(define-public (WithdrawFundsFromMarketplace (WithdrawalAmount uint))
  (let
    (
      (CurrentUserBalance (GetUserAvailableBalance tx-sender))
    )
    (asserts! (not (var-get MarketplaceSuspensionStatus)) ERR-MARKETPLACE-OPERATIONS-SUSPENDED)
    (asserts! (> WithdrawalAmount u0) ERR-INVALID-TRANSACTION-AMOUNT)
    (asserts! (>= CurrentUserBalance WithdrawalAmount) ERR-INSUFFICIENT-USER-BALANCE-FOR-WITHDRAWAL)
    
    ;; Update user balance
    (UpdateUserBalanceRecord tx-sender (- CurrentUserBalance WithdrawalAmount) u0)
    
    ;; Transfer STX from contract back to user
    (try! (as-contract (stx-transfer? WithdrawalAmount tx-sender tx-sender)))
    
    (ok (- CurrentUserBalance WithdrawalAmount))
  )
)

;; SECTION 10: CORE MODEL SWAPPING FUNCTIONALITY

;; Execute model swap transaction for user
(define-public (ExecuteModelSwap (TargetModelIdentifier uint))
  (let
    (
      (ValidatedModelId TargetModelIdentifier)
      (TargetModelData (unwrap! (map-get? AIModelRegistry { ModelIdentifier: ValidatedModelId }) ERR-MODEL-NOT-FOUND-IN-REGISTRY))
      (CurrentAssignedModel (GetUserAssignedModel tx-sender))
      (UserCurrentBalance (GetUserAvailableBalance tx-sender))
      (SwapTransactionCost (get AccessCostPerSwap TargetModelData))
      (CalculatedPlatformFee (CalculatePlatformFeeAmount SwapTransactionCost))
      (ModelOwnerPaymentAmount (- SwapTransactionCost CalculatedPlatformFee))
      (TargetModelOwnerPrincipal (get ModelOwnerPrincipal TargetModelData))
    )
    (asserts! (not (var-get MarketplaceSuspensionStatus)) ERR-MARKETPLACE-OPERATIONS-SUSPENDED)
    (asserts! (ValidateModelIdentifierInRange TargetModelIdentifier) ERR-INVALID-MODEL-IDENTIFIER-FORMAT)
    (asserts! (get IsCurrentlyActive TargetModelData) ERR-MODEL-CURRENTLY-INACTIVE)
    (asserts! (not (is-eq (some ValidatedModelId) CurrentAssignedModel)) ERR-CANNOT-SWAP-IDENTICAL-MODEL)
    (asserts! (>= UserCurrentBalance SwapTransactionCost) ERR-INSUFFICIENT-USER-FUNDS)
    
    ;; Process payment and update balances
    (UpdateUserBalanceRecord tx-sender (- UserCurrentBalance SwapTransactionCost) SwapTransactionCost)
    
    ;; Update user's active model assignment
    (map-set UserActiveModelAssignments
      { UserPrincipal: tx-sender }
      { 
        CurrentlyAssignedModelId: ValidatedModelId,
        AssignmentTimestamp: stacks-block-height,
        PreviousModelId: CurrentAssignedModel
      }
    )
    
    ;; Grant or update model access permissions
    (let
      (
        (ExistingAccessData (default-to 
          { HasValidAccess: false, InitialPurchaseBlockHeight: u0, LastAccessBlockHeight: u0, TotalSwapsToThisModel: u0 }
          (map-get? UserModelAccessPermissions { UserPrincipal: tx-sender, ModelIdentifier: ValidatedModelId })))
      )
      (map-set UserModelAccessPermissions
        { UserPrincipal: tx-sender, ModelIdentifier: ValidatedModelId }
        (merge ExistingAccessData {
          HasValidAccess: true,
          InitialPurchaseBlockHeight: (if (get HasValidAccess ExistingAccessData) 
            (get InitialPurchaseBlockHeight ExistingAccessData) 
            stacks-block-height),
          LastAccessBlockHeight: stacks-block-height,
          TotalSwapsToThisModel: (+ (get TotalSwapsToThisModel ExistingAccessData) u1)
        })
      )
    )
    
    ;; Update model statistics and analytics
    (map-set AIModelRegistry
      { ModelIdentifier: ValidatedModelId }
      (merge TargetModelData { 
        TotalSwapTransactions: (+ (get TotalSwapTransactions TargetModelData) u1),
        TotalRevenueEarned: (+ (get TotalRevenueEarned TargetModelData) ModelOwnerPaymentAmount)
      })
    )
    
    ;; Update platform revenue
    (var-set AccumulatedPlatformRevenue (+ (var-get AccumulatedPlatformRevenue) CalculatedPlatformFee))
    
    ;; Process payment to model owner (if different from platform)
    (if (not (is-eq TargetModelOwnerPrincipal ContractDeployer))
      (try! (as-contract (stx-transfer? ModelOwnerPaymentAmount tx-sender TargetModelOwnerPrincipal)))
      true
    )
    
    ;; Increment transaction counter
    (IncrementTransactionCounter)
    
    (ok ValidatedModelId)
  )
)

;; Execute multiple model swaps in batch
(define-public (ExecuteBatchModelSwaps (TargetModelIdentifiers (list 10 uint)))
  (let
    (
      (BatchSize (len TargetModelIdentifiers))
    )
    (asserts! (not (var-get MarketplaceSuspensionStatus)) ERR-MARKETPLACE-OPERATIONS-SUSPENDED)
    (asserts! (<= BatchSize MaximumBatchOperations) ERR-BATCH-OPERATION-LIMIT-EXCEEDED)
    
    (ok (map ExecuteModelSwap TargetModelIdentifiers))
  )
)

;; SECTION 11: EMERGENCY RECOVERY FUNCTIONS

;; Emergency fund recovery when marketplace is suspended
(define-public (EmergencyFundRecovery)
  (let
    (
      (UserEmergencyBalance (GetUserAvailableBalance tx-sender))
    )
    (asserts! (var-get MarketplaceSuspensionStatus) ERR-UNAUTHORIZED-USER-ACCESS)
    (asserts! (> UserEmergencyBalance u0) ERR-INSUFFICIENT-USER-FUNDS)
    
    ;; Reset user balance to zero
    (UpdateUserBalanceRecord tx-sender u0 u0)
    
    ;; Transfer all user funds back
    (try! (as-contract (stx-transfer? UserEmergencyBalance tx-sender tx-sender)))
    (ok UserEmergencyBalance)
  )
)

;; SECTION 12: CONTRACT INITIALIZATION

;; Initialize marketplace with default AI models
(define-public (InitializeMarketplaceWithDefaultModels)
  (begin
    (asserts! (IsContractDeployerCalling) ERR-UNAUTHORIZED-USER-ACCESS)
    
    ;; Create foundational AI models
    (try! (RegisterNewAIModel "GPT-4 Advanced" "State-of-the-art language model for complex reasoning" u2000000))
    (try! (RegisterNewAIModel "Claude Sonnet" "Balanced AI model for general-purpose applications" u1500000))
    (try! (RegisterNewAIModel "Llama 3 Open" "Open-source large language model for developers" u1000000))
    
    (ok true)
  )
)