-- | Public entrypoint for `morevi-shop`, re-exporting all service interfaces and workflows.
module Morevi.Shop
  ( module Morevi.Shop.Admin
  , module Morevi.Shop.Auth
  , module Morevi.Shop.Checkout
  , module Morevi.Shop.Cron
  , module Morevi.Shop.Outbox
  , module Morevi.Shop.Reconcile
  , module Morevi.Shop.Types
  ) where

import Morevi.Shop.Admin
  ( adminCancel
  , adminMarkPickedUp
  , adminMarkReady
  , adminSoldInShop
  )
import Morevi.Shop.Auth
  ( normalizeEmail
  , requestLoginCode
  , verifyLoginCode
  )
import Morevi.Shop.Checkout
  ( checkout
  , checkoutWithRetries
  , continuePaying
  , ensureBankOrder
  )
import Morevi.Shop.Cron
  ( advanceOrderRefund
  , advanceRefunds
  , reconcilePendingOrders
  , recoverAwaitingBankOrders
  , runCronTick
  )
import Morevi.Shop.Outbox
  ( flushAlerts
  , flushOutbox
  , invalidateProductsBestEffort
  )
import Morevi.Shop.Reconcile
  ( reconcileByBankOrderId
  , reconcileOrder
  , reconcileOrderCore
  )
import Morevi.Shop.Types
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
  )
