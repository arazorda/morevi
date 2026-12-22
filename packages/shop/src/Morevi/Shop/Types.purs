-- | Service interfaces, persistent record snapshots, and workflow inputs/outputs for the shop.
-- | All services are plain records of `Aff` functions with zero npm or driver imports so
-- | `purs-prove --backend-es` can explore every interleaving without unknown JavaScript.
module Morevi.Shop.Types
  ( AdminError(..)
  , AlertRecord
  , AlertSendState(..)
  , AuthError(..)
  , BankCreateFailure(..)
  , BankCreateOrderInput
  , BankReceiptStatus(..)
  , BankRefundFailure(..)
  , BankService
  , BankStatusFailure(..)
  , CacheService
  , CheckoutError(..)
  , CheckoutRequest
  , CheckoutResult(..)
  , ClockService
  , CronSummary
  , CustomerEmail
  , DatabaseService
  , IdService
  , LatePaymentPaidResult(..)
  , LoginCodeCreateError(..)
  , LoginCodeEmail
  , LoginCodeRecord
  , LoginCodeVerifyResult(..)
  , MailService
  , NewLoginCode
  , NewOrder
  , OrderRecord
  , OutboxFlushSummary
  , OutboxItem
  , ReconcileResult(..)
  , ReserveBatchError(..)
  , Services
  , ShopAlertNotification
  , SoldInShopBatchResult(..)
  , SoldInShopResult(..)
  , loginCodeRateLimitMax
  , loginCodeRateLimitWindow
  , refundIdempotencyKey
  , unpaidBrowserIdOf
  ) where

import Prelude

import Data.Either (Either)
import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe(..))
import Effect.Aff (Aff)
import Morevi.Cart (CartError, CartLine, ProductId)
import Morevi.Fulfilment (Fulfilment)
import Morevi.Language (Language)
import Morevi.Money (Money)
import Morevi.Order
  ( AlertKind
  , AlertLatch
  , BankPaymentDetails
  , OrderEmailKind
  , OrderState
  , OutboxEntry
  , PaymentMismatch
  , PaymentReport
  , isUnpaid
  )
import Morevi.Time (Duration, Timestamp)
import Morevi.Time as Time

-- | Maximum number of login codes an email address may request per rate-limit window.
loginCodeRateLimitMax :: Int
loginCodeRateLimitMax = 3

-- | Sliding window for database-enforced per-email login code rate limiting.
loginCodeRateLimitWindow :: Duration
loginCodeRateLimitWindow = Time.minutes 10.0

-- | Deterministic idempotency key for refund requests so retries and crash recovery always
-- | send the same key to Bank of Georgia.
refundIdempotencyKey :: String -> String
refundIdempotencyKey orderId = "refund:" <> orderId

-- | Derived `orders.unpaid_browser_id` value: `Just browserId` while unpaid, `Nothing` (`NULL`)
-- | once the order leaves `Unpaid`, enforcing at most one unpaid order per browser.
unpaidBrowserIdOf :: OrderState -> String -> Maybe String
unpaidBrowserIdOf state browserId =
  if isUnpaid state then Just browserId else Nothing

-- | Persistent order snapshot stored in the database.
type OrderRecord =
  { id :: String
  , orderNumber :: String
  , accessToken :: String
  , browserId :: String
  , unpaidBrowserId :: Maybe String
  , customerEmail :: String
  , language :: Language
  , fulfilment :: Fulfilment
  , lines :: Array CartLine
  , total :: Money
  , bankIdempotencyKey :: String
  , bankOrderId :: Maybe String
  , paymentUrl :: Maybe String
  , state :: OrderState
  , alerts :: AlertLatch
  , createdAt :: Timestamp
  }

-- | Payload inserted atomically in checkout step 1.
type NewOrder =
  { id :: String
  , orderNumber :: String
  , accessToken :: String
  , browserId :: String
  , customerEmail :: String
  , language :: Language
  , fulfilment :: Fulfilment
  , lines :: Array CartLine
  , total :: Money
  , bankIdempotencyKey :: String
  , createdAt :: Timestamp
  }

-- | Email queued in the outbox table in the same atomic batch as the order transition.
type OutboxItem =
  { id :: String
  , orderId :: String
  , orderNumber :: String
  , accessToken :: String
  , recipient :: String
  , language :: Language
  , kind :: OrderEmailKind
  , entry :: OutboxEntry
  , createdAt :: Timestamp
  }

data AlertSendState
  = AlertPending
  | AlertClaimed { claimedUntil :: Timestamp }
  | AlertSent

derive instance Eq AlertSendState
derive instance Ord AlertSendState
derive instance Generic AlertSendState _

instance Show AlertSendState where
  show = case _ of
    AlertPending -> "AlertPending"
    AlertClaimed r -> "AlertClaimed { claimedUntil: " <> show r.claimedUntil <> " }"
    AlertSent -> "AlertSent"

-- | Recorded shop alert (at most one per `(orderId, kind)`).
type AlertRecord =
  { orderId :: String
  , orderNumber :: String
  , kind :: AlertKind
  , sendState :: AlertSendState
  , createdAt :: Timestamp
  }

-- | Stored hashed login code for email OTP authentication.
type LoginCodeRecord =
  { id :: String
  , email :: String
  , codeHash :: String
  , attempts :: Int
  , used :: Boolean
  , createdAt :: Timestamp
  , expiresAt :: Timestamp
  }

type NewLoginCode =
  { id :: String
  , email :: String
  , codeHash :: String
  , createdAt :: Timestamp
  , expiresAt :: Timestamp
  , rateLimitWindowStart :: Timestamp
  }

-- | Constraint failures returned by the atomic checkout step-1 batch.
data ReserveBatchError
  = UniqueUnpaidBrowser
  | UniqueOrderId
  | ProductMissing
  | PriceMismatch
  | InsufficientStock

derive instance Eq ReserveBatchError
derive instance Ord ReserveBatchError

instance Show ReserveBatchError where
  show = case _ of
    UniqueUnpaidBrowser -> "UniqueUnpaidBrowser"
    UniqueOrderId -> "UniqueOrderId"
    ProductMissing -> "ProductMissing"
    PriceMismatch -> "PriceMismatch"
    InsufficientStock -> "InsufficientStock"

data LatePaymentPaidResult
  = LatePaymentStockRetaken OrderRecord
  | LatePaymentNoStock
  | LatePaymentNotRejected (Maybe OrderRecord)

derive instance Eq LatePaymentPaidResult

instance Show LatePaymentPaidResult where
  show = case _ of
    LatePaymentStockRetaken o -> "LatePaymentStockRetaken " <> show o.id
    LatePaymentNoStock -> "LatePaymentNoStock"
    LatePaymentNotRejected _ -> "LatePaymentNotRejected"

data SoldInShopBatchResult
  = SoldInShopUpdated { remainingStock :: Int, activeOnlineReservations :: Int }
  | SoldInShopProductMissing
  | SoldInShopBlocked { availableStock :: Int, reservedOnline :: Int }

derive instance Eq SoldInShopBatchResult

instance Show SoldInShopBatchResult where
  show = case _ of
    SoldInShopUpdated r -> "SoldInShopUpdated " <> show r
    SoldInShopProductMissing -> "SoldInShopProductMissing"
    SoldInShopBlocked r -> "SoldInShopBlocked " <> show r

data LoginCodeCreateError = LoginCodeRateLimited

derive instance Eq LoginCodeCreateError

instance Show LoginCodeCreateError where
  show LoginCodeRateLimited = "LoginCodeRateLimited"

data LoginCodeVerifyResult
  = LoginCodeVerified String
  | LoginCodeNotFound
  | LoginCodeAlreadyUsed
  | LoginCodeExpired
  | LoginCodeTooManyAttempts
  | LoginCodeMismatch

derive instance Eq LoginCodeVerifyResult

instance Show LoginCodeVerifyResult where
  show = case _ of
    LoginCodeVerified email -> "LoginCodeVerified " <> show email
    LoginCodeNotFound -> "LoginCodeNotFound"
    LoginCodeAlreadyUsed -> "LoginCodeAlreadyUsed"
    LoginCodeExpired -> "LoginCodeExpired"
    LoginCodeTooManyAttempts -> "LoginCodeTooManyAttempts"
    LoginCodeMismatch -> "LoginCodeMismatch"

-- | Every write method corresponds to a single atomic database batch matching PLAN.md rules.
type DatabaseService =
  { reserveOrder :: NewOrder -> Aff (Either ReserveBatchError Unit)
  , findOrderById :: String -> Aff (Maybe OrderRecord)
  , findOrderByBankOrderId :: String -> Aff (Maybe OrderRecord)
  , findUnpaidOrderByBrowser :: String -> Aff (Maybe OrderRecord)
  , saveBankOrder :: String -> BankPaymentDetails -> Aff (Maybe OrderRecord)
  , rejectAwaitingBankOrder :: String -> Aff (Maybe OrderRecord)
  , markOrderPaid :: { orderId :: String, outboxId :: String, now :: Timestamp } -> Aff { order :: Maybe OrderRecord, transitioned :: Boolean }
  , markOrderRejected :: String -> Aff { order :: Maybe OrderRecord, transitioned :: Boolean }
  , applyLatePaymentPaid :: { orderId :: String, outboxId :: String, now :: Timestamp } -> Aff LatePaymentPaidResult
  , markLatePaymentRefundWanted :: String -> Aff { order :: Maybe OrderRecord, transitioned :: Boolean }
  , latchOrderAlert :: { orderId :: String, kind :: AlertKind, now :: Timestamp } -> Aff { order :: Maybe OrderRecord, newlyLatched :: Boolean }
  , listAwaitingBankOrder :: Aff (Array OrderRecord)
  , listAwaitingPayment :: Aff (Array OrderRecord)
  , listPendingRefunds :: Aff (Array OrderRecord)
  , markRefundRequested :: String -> Aff (Maybe OrderRecord)
  , markRefundConfirmed :: { orderId :: String, outboxId :: String, now :: Timestamp } -> Aff { order :: Maybe OrderRecord, transitioned :: Boolean }
  , markRefundRefused :: { orderId :: String, now :: Timestamp } -> Aff { order :: Maybe OrderRecord, transitioned :: Boolean }
  , claimDueOutbox :: Timestamp -> Aff (Array OutboxItem)
  , markOutboxSent :: String -> Aff Unit
  , recordOutboxFailure :: { outboxId :: String, now :: Timestamp } -> Aff { alertLatched :: Boolean }
  , claimDueAlerts :: Timestamp -> Aff (Array AlertRecord)
  , markAlertSent :: { orderId :: String, kind :: AlertKind } -> Aff Unit
  , adminMarkReady :: { orderId :: String, outboxId :: String, now :: Timestamp } -> Aff (Either AdminError OrderRecord)
  , adminMarkPickedUp :: String -> Aff (Either AdminError OrderRecord)
  , adminCancel :: { orderId :: String, restock :: Boolean } -> Aff (Either AdminError OrderRecord)
  , adminSoldInShop :: { productId :: ProductId, quantity :: Int } -> Aff SoldInShopBatchResult
  , createLoginCode :: NewLoginCode -> Aff (Either LoginCodeCreateError Unit)
  , verifyLoginCode :: { email :: String, codeHash :: String, now :: Timestamp } -> Aff LoginCodeVerifyResult
  }

type BankCreateOrderInput =
  { idempotencyKey :: String
  , externalOrderId :: String
  , accessToken :: String
  , language :: Language
  , total :: Money
  , lines :: Array CartLine
  }

data BankCreateFailure
  = BankCreateDefinitiveRefusal Int String
  | BankCreateTransientError String

derive instance Eq BankCreateFailure

instance Show BankCreateFailure where
  show = case _ of
    BankCreateDefinitiveRefusal code msg -> "BankCreateDefinitiveRefusal " <> show code <> " " <> show msg
    BankCreateTransientError msg -> "BankCreateTransientError " <> show msg

data BankReceiptStatus
  = ReceiptPending
  | ReceiptPaid PaymentReport
  | ReceiptRejected
  | ReceiptRefundRequested
  | ReceiptRefunded
  | ReceiptRefundRefused

derive instance Eq BankReceiptStatus

instance Show BankReceiptStatus where
  show = case _ of
    ReceiptPending -> "ReceiptPending"
    ReceiptPaid report -> "ReceiptPaid " <> show report
    ReceiptRejected -> "ReceiptRejected"
    ReceiptRefundRequested -> "ReceiptRefundRequested"
    ReceiptRefunded -> "ReceiptRefunded"
    ReceiptRefundRefused -> "ReceiptRefundRefused"

data BankStatusFailure
  = BankStatusNotFound
  | BankStatusTransientError String

derive instance Eq BankStatusFailure

instance Show BankStatusFailure where
  show = case _ of
    BankStatusNotFound -> "BankStatusNotFound"
    BankStatusTransientError msg -> "BankStatusTransientError " <> show msg

data BankRefundFailure
  = BankRefundRefused String
  | BankRefundTransientError String

derive instance Eq BankRefundFailure

instance Show BankRefundFailure where
  show = case _ of
    BankRefundRefused msg -> "BankRefundRefused " <> show msg
    BankRefundTransientError msg -> "BankRefundTransientError " <> show msg

type BankService =
  { createOrder :: BankCreateOrderInput -> Aff (Either BankCreateFailure BankPaymentDetails)
  , getOrderStatus :: String -> Aff (Either BankStatusFailure BankReceiptStatus)
  , requestRefund :: { bankOrderId :: String, idempotencyKey :: String } -> Aff (Either BankRefundFailure Unit)
  }

type CustomerEmail =
  { outboxId :: String
  , orderId :: String
  , orderNumber :: String
  , accessToken :: String
  , recipient :: String
  , language :: Language
  , kind :: OrderEmailKind
  }

type LoginCodeEmail =
  { recipient :: String
  , language :: Language
  , code :: String
  }

type ShopAlertNotification =
  { orderId :: String
  , orderNumber :: String
  , kind :: AlertKind
  }

type MailService =
  { sendOrderEmail :: CustomerEmail -> Aff (Either String Unit)
  , sendDirectLoginCode :: LoginCodeEmail -> Aff (Either String Unit)
  , sendShopAlert :: ShopAlertNotification -> Aff (Either String Unit)
  }

type ClockService =
  { now :: Aff Timestamp
  }

type IdService =
  { newOrderId :: Aff String
  , newOrderNumber :: Aff String
  , newAccessToken :: Aff String
  , newIdempotencyKey :: Aff String
  , newOutboxId :: Aff String
  , newLoginCodeId :: Aff String
  , newLoginCode :: Aff String
  , hashLoginCode :: String -> Aff String
  }

type CacheService =
  { invalidateProducts :: Array ProductId -> Aff Unit
  }

type Services =
  { db :: DatabaseService
  , bank :: BankService
  , mail :: MailService
  , clock :: ClockService
  , ids :: IdService
  , cache :: CacheService
  }

-- | Inputs and outputs for checkout.
type CheckoutRequest =
  { browserId :: String
  , customerEmail :: String
  , language :: Language
  , fulfilment :: Fulfilment
  , lines :: Array CartLine
  }

data CheckoutError
  = CheckoutInvalidCart CartError
  | CheckoutDuplicateProduct ProductId
  | CheckoutInvalidEmail
  | CheckoutProductUnavailable
  | CheckoutPriceChanged
  | CheckoutOutOfStock
  | CheckoutBankRefused String
  | CheckoutBankUnavailable String
  | CheckoutConflict

derive instance Eq CheckoutError

instance Show CheckoutError where
  show = case _ of
    CheckoutInvalidCart err -> "CheckoutInvalidCart (" <> show err <> ")"
    CheckoutDuplicateProduct pid -> "CheckoutDuplicateProduct " <> show pid
    CheckoutInvalidEmail -> "CheckoutInvalidEmail"
    CheckoutProductUnavailable -> "CheckoutProductUnavailable"
    CheckoutPriceChanged -> "CheckoutPriceChanged"
    CheckoutOutOfStock -> "CheckoutOutOfStock"
    CheckoutBankRefused msg -> "CheckoutBankRefused " <> show msg
    CheckoutBankUnavailable msg -> "CheckoutBankUnavailable " <> show msg
    CheckoutConflict -> "CheckoutConflict"

data CheckoutResult
  = RedirectToBank { order :: OrderRecord, paymentUrl :: String, resumed :: Boolean }
  | OrderAlreadySettled OrderRecord

derive instance Eq CheckoutResult

instance Show CheckoutResult where
  show = case _ of
    RedirectToBank r -> "RedirectToBank { order: " <> show r.order.id <> ", paymentUrl: " <> show r.paymentUrl <> ", resumed: " <> show r.resumed <> " }"
    OrderAlreadySettled o -> "OrderAlreadySettled " <> show o.id

-- | Result of reconciling an order with the bank.
data ReconcileResult
  = ReconcileNotFound
  | ReconcileIgnored
  | ReconcileBankUnavailable OrderRecord
  | ReconcileUnchanged OrderRecord
  | ReconcilePaid OrderRecord
  | ReconcileRejected OrderRecord
  | ReconcileLatePaymentRefundWanted OrderRecord
  | ReconcileAmountMismatch { order :: OrderRecord, mismatch :: PaymentMismatch }

derive instance Eq ReconcileResult

instance Show ReconcileResult where
  show = case _ of
    ReconcileNotFound -> "ReconcileNotFound"
    ReconcileIgnored -> "ReconcileIgnored"
    ReconcileBankUnavailable o -> "ReconcileBankUnavailable " <> show o.id
    ReconcileUnchanged o -> "ReconcileUnchanged " <> show o.id
    ReconcilePaid o -> "ReconcilePaid " <> show o.id
    ReconcileRejected o -> "ReconcileRejected " <> show o.id
    ReconcileLatePaymentRefundWanted o -> "ReconcileLatePaymentRefundWanted " <> show o.id
    ReconcileAmountMismatch r -> "ReconcileAmountMismatch { order: " <> show r.order.id <> ", mismatch: " <> show r.mismatch <> " }"

-- | Admin workflow errors and outputs.
data AdminError
  = AdminOrderNotFound
  | AdminProductNotFound
  | AdminInvalidOrderState OrderState
  | AdminInvalidQuantity
  | AdminInsufficientStock { productId :: ProductId, requested :: Int, available :: Int }

derive instance Eq AdminError

instance Show AdminError where
  show = case _ of
    AdminOrderNotFound -> "AdminOrderNotFound"
    AdminProductNotFound -> "AdminProductNotFound"
    AdminInvalidOrderState s -> "AdminInvalidOrderState (" <> show s <> ")"
    AdminInvalidQuantity -> "AdminInvalidQuantity"
    AdminInsufficientStock r -> "AdminInsufficientStock " <> show r

data SoldInShopResult
  = SoldInShopRecorded { productId :: ProductId, remainingStock :: Int, activeOnlineReservations :: Int }
  | SoldInShopWarnOnlineReservation { productId :: ProductId, availableStock :: Int, reservedOnline :: Int }

derive instance Eq SoldInShopResult

instance Show SoldInShopResult where
  show = case _ of
    SoldInShopRecorded r -> "SoldInShopRecorded " <> show r
    SoldInShopWarnOnlineReservation r -> "SoldInShopWarnOnlineReservation " <> show r

-- | Auth workflow errors.
data AuthError
  = AuthInvalidEmail
  | AuthRateLimited
  | AuthDeliveryFailed String
  | AuthCodeNotFound
  | AuthCodeAlreadyUsed
  | AuthCodeExpired
  | AuthTooManyAttempts
  | AuthInvalidCode

derive instance Eq AuthError

instance Show AuthError where
  show = case _ of
    AuthInvalidEmail -> "AuthInvalidEmail"
    AuthRateLimited -> "AuthRateLimited"
    AuthDeliveryFailed msg -> "AuthDeliveryFailed " <> show msg
    AuthCodeNotFound -> "AuthCodeNotFound"
    AuthCodeAlreadyUsed -> "AuthCodeAlreadyUsed"
    AuthCodeExpired -> "AuthCodeExpired"
    AuthTooManyAttempts -> "AuthTooManyAttempts"
    AuthInvalidCode -> "AuthInvalidCode"

type OutboxFlushSummary =
  { claimed :: Int
  , sent :: Int
  , failed :: Int
  , alertsLatched :: Int
  }

type CronSummary =
  { bankOrdersRecovered :: Int
  , ordersReconciled :: Int
  , refundsAdvanced :: Int
  , outbox :: OutboxFlushSummary
  , alertsSent :: Int
  }
