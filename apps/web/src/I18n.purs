-- | Languages of Morevi: Georgian at `/` and English at `/en`, sharing one route tree.
-- | All UI copy lives in one record type so a missing translation is a compile error.
module I18n
  ( Locale(..)
  , Copy
  , locales
  , localeToLangCode
  , getSiteOrigin
  , copy
  , formatGelLocalized
  , localizedCondition
  , localizedOrderState
  ) where

import Prelude

import Data.Maybe (Maybe(..), fromMaybe)
import Effect (Effect)
import Morevi.Discogs (conditionLabel, parseCondition)
import Morevi.Money (Money(..), formatGel)
import TanStack.Router (Locales, defineLocales)
import TanStack.Start (getPublicEnv)
import Type.Proxy (Proxy(..))

data Locale = Georgian | English

derive instance Eq Locale

locales :: Locales Locale
locales = defineLocales
  { code: case _ of
      Georgian -> "ka"
      English -> "en"
  , default: Georgian
  , prefixed: [ English ]
  }

localeToLangCode :: Locale -> String
localeToLangCode = case _ of
  Georgian -> "ka"
  English -> "en"

getSiteOrigin :: Effect String
getSiteOrigin = fromMaybe "https://morevi.ge" <$> getPublicEnv (Proxy :: Proxy "VITE_SITE_ORIGIN")

formatGelLocalized :: Locale -> Int -> String
formatGelLocalized locale tetri = formatGel (Money tetri) <> " " <> (copy locale).currency

localizedCondition :: Locale -> String -> String
localizedCondition locale raw = case parseCondition raw of
  Nothing -> raw
  Just c ->
    let
      labels = conditionLabel c
    in
      case locale of
        Georgian -> labels.ka
        English -> labels.en

localizedOrderState :: Locale -> String -> String
localizedOrderState locale = case _ of
  "awaiting_bank_order" -> (copy locale).stateAwaitingPayment
  "awaiting_payment" -> (copy locale).stateAwaitingPayment
  "paid" -> (copy locale).statePaid
  "ready" -> (copy locale).stateReady
  "picked_up" -> (copy locale).statePickedUp
  "rejected" -> (copy locale).stateRejected
  "refund_wanted" -> (copy locale).stateRefundPending
  "refund_requested" -> (copy locale).stateRefundPending
  "refund_done" -> (copy locale).stateRefunded
  "refund_refused" -> (copy locale).stateRefundRefused
  other -> other

type Copy =
  { siteName :: String
  , tagline :: String
  , catalogueHeading :: String
  , catalogueSubheading :: String
  , catalogueEmpty :: String
  , catalogueNoMatches :: String
  , searchPlaceholder :: String
  , allCategories :: String
  , clearFilters :: String
  , homeLink :: String
  , cartLink :: String
  , profileLink :: String
  , adminLink :: String
  , otherLanguage :: String
  , footerPickupNote :: String
  , labelPrefix :: String
  , catnoLabel :: String
  , yearLabel :: String
  , countryLabel :: String
  , formatLabel :: String
  , conditionLabelText :: String
  , sleeveConditionLabel :: String
  , pricePrefix :: String
  , stockPrefix :: String
  , lastCopy :: String
  , outOfStock :: String
  , addToCart :: String
  , addedToCart :: String
  , tracklistHeading :: String
  , previewVideo :: String
  , hidePreview :: String
  , backToCatalogue :: String
  , notFoundHeading :: String
  , notFoundBody :: String
  , currency :: String
  -- Cart & Checkout
  , cartHeading :: String
  , cartEmpty :: String
  , cartQuantity :: String
  , removeItem :: String
  , pickupMethodLabel :: String
  , pickupFree :: String
  , totalLabel :: String
  , emailLabel :: String
  , emailPlaceholder :: String
  , payWithBog :: String
  , continuePaying :: String
  , checkoutLoading :: String
  , checkoutNote :: String
  , errPriceChanged :: String
  , errOutOfStock :: String
  , errUnavailable :: String
  , errInvalidEmail :: String
  , errBankUnavailable :: String
  -- Order status
  , orderHeading :: String
  , orderNumberLabel :: String
  , orderStatusLabel :: String
  , orderCheckingBank :: String
  , orderRefresh :: String
  , orderPickupHint :: String
  , orderItemsHeading :: String
  , orderNotFound :: String
  , stateAwaitingPayment :: String
  , statePaid :: String
  , stateReady :: String
  , statePickedUp :: String
  , stateRejected :: String
  , stateRefundPending :: String
  , stateRefunded :: String
  , stateRefundRefused :: String
  -- Profile / OTP login
  , profileHeading :: String
  , loginIntro :: String
  , sendCodeBtn :: String
  , codeSentNotice :: String
  , codeLabel :: String
  , codePlaceholder :: String
  , verifyCodeBtn :: String
  , logoutBtn :: String
  , signedInAs :: String
  , yourOrdersHeading :: String
  , noOrdersYet :: String
  , legacyOrdersHeading :: String
  , openOrder :: String
  , openAdmin :: String
  -- Admin
  , adminHeading :: String
  , adminLoginRequired :: String
  , adminForbidden :: String
  , tabOrders :: String
  , tabAlerts :: String
  , tabShopSales :: String
  , tabDiscogs :: String
  , tabWordPress :: String
  , tabDrafts :: String
  , refreshBtn :: String
  , markReadyBtn :: String
  , markPickedUpBtn :: String
  , cancelOrderBtn :: String
  , restockCheckbox :: String
  , soldInShopBtn :: String
  , onlineReservedPrefix :: String
  , alertsHeading :: String
  , failedOutboxHeading :: String
  , stuckOrdersHeading :: String
  , allClear :: String
  , discogsFoldersHeading :: String
  , startImportBtn :: String
  , discogsRunsHeading :: String
  , wordpressHeading :: String
  , wordpressNotConfigured :: String
  , cancelRunBtn :: String
  , draftsHeading :: String
  , noDrafts :: String
  , sameReleaseWarning :: String
  , saveDraftBtn :: String
  , publishDraftBtn :: String
  , priceRequiredHint :: String
  , categoriesInputHint :: String
  }

copy :: Locale -> Copy
copy = case _ of
  Georgian ->
    { siteName: "მორევი"
    , tagline: "ვინილის ფირფიტების მაღაზია · თბილისი"
    , catalogueHeading: "კატალოგი"
    , catalogueSubheading: "არჩეული ვინილის ფირფიტები ადგილზე გატანით თბილისში."
    , catalogueEmpty: "კატალოგი ჯერ ცარიელია."
    , catalogueNoMatches: "მოთხოვნის მიხედვით ფირფიტა ვერ მოიძებნა."
    , searchPlaceholder: "ძებნა: არტისტი, სათაური, ლეიბლი..."
    , allCategories: "ყველა"
    , clearFilters: "გასუფთავება"
    , homeLink: "კატალოგი"
    , cartLink: "კალათა"
    , profileLink: "პროფილი"
    , adminLink: "ადმინი"
    , otherLanguage: "English"
    , footerPickupNote: "გატანა თბილისის მაღაზიიდან · გადახდა საქართველოს ბანკის ბარათით"
    , labelPrefix: "ლეიბლი: "
    , catnoLabel: "კატ. №"
    , yearLabel: "წელი"
    , countryLabel: "ქვეყანა"
    , formatLabel: "ფორმატი"
    , conditionLabelText: "მდგომარეობა"
    , sleeveConditionLabel: "ყდა"
    , pricePrefix: "ფასი: "
    , stockPrefix: "მარაგში: "
    , lastCopy: "ბოლო ეგზემპლარი"
    , outOfStock: "ამოიწურა"
    , addToCart: "კალათაში დამატება"
    , addedToCart: "დაემატა კალათაში"
    , tracklistHeading: "ტრეკლისტი"
    , previewVideo: "მოსმენა"
    , hidePreview: "დამალვა"
    , backToCatalogue: "← კატალოგში დაბრუნება"
    , notFoundHeading: "404 — ვერ მოიძებნა"
    , notFoundBody: "მოთხოვნილი გვერდი ან ფირფიტა არ არსებობს."
    , currency: "₾"
    , cartHeading: "კალათა"
    , cartEmpty: "თქვენი კალათა ცარიელია."
    , cartQuantity: "რაოდენობა"
    , removeItem: "წაშლა"
    , pickupMethodLabel: "მიწოდება: მაღაზიიდან გატანა (თბილისი)"
    , pickupFree: "უფასო"
    , totalLabel: "სულ"
    , emailLabel: "ელ. ფოსტა (დასტურისა და შეტყობინებისთვის)"
    , emailPlaceholder: "you@example.com"
    , payWithBog: "გადახდა ბარათით (საქართველოს ბანკი)"
    , continuePaying: "გადახდის გაგრძელება"
    , checkoutLoading: "მიმდინარეობს შეკვეთის შექმნა..."
    , checkoutNote: "შეკვეთა დაიჯავშნება 15 წუთით ბანკში გადახდის დასრულებამდე."
    , errPriceChanged: "ფირფიტის ფასი შეიცვალა. განაახლეთ კატალოგი და სცადეთ თავიდან."
    , errOutOfStock: "არჩეული რაოდენობა მარაგში აღარ არის."
    , errUnavailable: "ერთი ან მეტი ფირფიტა აღარ არის ხელმისაწვდომი."
    , errInvalidEmail: "გთხოვთ მიუთითოთ სწორი ელ. ფოსტა."
    , errBankUnavailable: "ბანკის სერვისი დროებით მიუწვდომელია, სცადეთ ცოტა ხანში."
    , orderHeading: "შეკვეთა"
    , orderNumberLabel: "შეკვეთის ნომერი"
    , orderStatusLabel: "სტატუსი"
    , orderCheckingBank: "ვამოწმებთ გადახდის სტატუსს ბანკთან..."
    , orderRefresh: "სტატუსის განახლება"
    , orderPickupHint: "როგორც კი ფირფიტა მზად იქნება გასატანად, მიიღებთ შეტყობინებას ელ. ფოსტაზე."
    , orderItemsHeading: "შეკვეთილი პოზიციები"
    , orderNotFound: "შეკვეთა ვერ მოიძებნა."
    , stateAwaitingPayment: "გადახდის მოლოდინში"
    , statePaid: "გადახდილია"
    , stateReady: "მზადაა გასატანად"
    , statePickedUp: "გატანილია"
    , stateRejected: "გაუქმებულია"
    , stateRefundPending: "თანხის დაბრუნება მიმდინარეობს"
    , stateRefunded: "თანხა დაბრუნებულია"
    , stateRefundRefused: "თანხის დაბრუნება უარყოფილია"
    , profileHeading: "პროფილი"
    , loginIntro: "შესვლა ელ. ფოსტაზე გამოგზავნილი 6-ნიშნა კოდით (პაროლის გარეშე)."
    , sendCodeBtn: "კოდის გაგზავნა"
    , codeSentNotice: "ერთჯერადი კოდი გაიგზავნა თქვენს ელ. ფოსტაზე (მოქმედებს 10 წუთი)."
    , codeLabel: "6-ნიშნა კოდი"
    , codePlaceholder: "123456"
    , verifyCodeBtn: "შესვლა"
    , logoutBtn: "გამოსვლა"
    , signedInAs: "შესული ხართ როგორც: "
    , yourOrdersHeading: "თქვენი შეკვეთები"
    , noOrdersYet: "შეკვეთები ჯერ არ გაქვთ."
    , legacyOrdersHeading: "ძველი შეკვეთები (არქივი)"
    , openOrder: "ნახვა"
    , openAdmin: "ადმინ პანელში გადასვლა"
    , adminHeading: "ადმინ პანელი"
    , adminLoginRequired: "ადმინ პანელისთვის ჯერ შედით პროფილში."
    , adminForbidden: "ამ ანგარიშს ადმინის უფლება არ აქვს."
    , tabOrders: "შეკვეთები"
    , tabAlerts: "გაფრთხილებები"
    , tabShopSales: "მაღაზიაში გაყიდვა"
    , tabDiscogs: "Discogs იმპორტი"
    , tabWordPress: "WordPress იმპორტი"
    , tabDrafts: "დრაფტები"
    , refreshBtn: "განახლება"
    , markReadyBtn: "მზადაა გასატანად"
    , markPickedUpBtn: "გატანილია"
    , cancelOrderBtn: "გაუქმება და დაბრუნება"
    , restockCheckbox: "დაბრუნდეს მარაგში"
    , soldInShopBtn: "გაიყიდა მაღაზიაში (-1)"
    , onlineReservedPrefix: "ონლაინ დაჯავშნილი: "
    , alertsHeading: "შეკვეთის შეტყობინებები"
    , failedOutboxHeading: "წარუმატებელი მეილები"
    , stuckOrdersHeading: "გაჭედილი შეკვეთები"
    , allClear: "ყველაფერი წესრიგშია."
    , discogsFoldersHeading: "Discogs ფოლდერები"
    , startImportBtn: "იმპორტის დაწყება"
    , discogsRunsHeading: "იმპორტის გაშვებები"
    , wordpressHeading: "WordPress / WooCommerce მიგრაცია"
    , wordpressNotConfigured: "WordPress API პარამეტრები ჯერ არ არის კონფიგურირებული."
    , cancelRunBtn: "გაჩერება"
    , draftsHeading: "იმპორტირებული დრაფტები"
    , noDrafts: "განსახილველი დრაფტები არ არის."
    , sameReleaseWarning: "ამ რელიზის სხვა ეგზემპლარი უკვე არსებობს ბაზაში"
    , saveDraftBtn: "შენახვა"
    , publishDraftBtn: "გამოქვეყნება"
    , priceRequiredHint: "გამოქვეყნებამდე მიუთითეთ ფასი (> 0)."
    , categoriesInputHint: "კატეგორიები (მძიმით გამოყოფილი)"
    }
  English ->
    { siteName: "Morevi"
    , tagline: "Vinyl record shop · Tbilisi"
    , catalogueHeading: "Catalogue"
    , catalogueSubheading: "Curated vinyl records for in-store pickup in Tbilisi."
    , catalogueEmpty: "The catalogue is currently empty."
    , catalogueNoMatches: "No records match your current search or category."
    , searchPlaceholder: "Search artist, title, label, cat#..."
    , allCategories: "All"
    , clearFilters: "Clear"
    , homeLink: "Catalogue"
    , cartLink: "Cart"
    , profileLink: "Profile"
    , adminLink: "Admin"
    , otherLanguage: "ქართული"
    , footerPickupNote: "Pickup at our Tbilisi shop · Card payments via Bank of Georgia"
    , labelPrefix: "Label: "
    , catnoLabel: "Cat#"
    , yearLabel: "Year"
    , countryLabel: "Country"
    , formatLabel: "Format"
    , conditionLabelText: "Media"
    , sleeveConditionLabel: "Sleeve"
    , pricePrefix: "Price: "
    , stockPrefix: "In stock: "
    , lastCopy: "Last copy"
    , outOfStock: "Sold out"
    , addToCart: "Add to cart"
    , addedToCart: "Added to cart"
    , tracklistHeading: "Tracklist"
    , previewVideo: "Listen"
    , hidePreview: "Hide"
    , backToCatalogue: "← Back to catalogue"
    , notFoundHeading: "404 — Not Found"
    , notFoundBody: "The requested page or record does not exist."
    , currency: "GEL"
    , cartHeading: "Cart"
    , cartEmpty: "Your cart is empty."
    , cartQuantity: "Qty"
    , removeItem: "Remove"
    , pickupMethodLabel: "Fulfilment: Store pickup (Tbilisi)"
    , pickupFree: "Free"
    , totalLabel: "Total"
    , emailLabel: "Email (for confirmation & pickup notice)"
    , emailPlaceholder: "you@example.com"
    , payWithBog: "Pay by card (Bank of Georgia)"
    , continuePaying: "Continue paying"
    , checkoutLoading: "Creating order..."
    , checkoutNote: "Records are reserved for 15 minutes while you complete payment with Bank of Georgia."
    , errPriceChanged: "A record's price changed. Please refresh the catalogue and try again."
    , errOutOfStock: "Requested quantity is no longer in stock."
    , errUnavailable: "One or more records are no longer available."
    , errInvalidEmail: "Please enter a valid email address."
    , errBankUnavailable: "Payment gateway is temporarily unavailable. Please try again shortly."
    , orderHeading: "Order"
    , orderNumberLabel: "Order number"
    , orderStatusLabel: "Status"
    , orderCheckingBank: "Checking payment status with Bank of Georgia..."
    , orderRefresh: "Refresh status"
    , orderPickupHint: "We will email you as soon as your records are ready for pickup."
    , orderItemsHeading: "Items"
    , orderNotFound: "Order not found."
    , stateAwaitingPayment: "Awaiting payment"
    , statePaid: "Paid"
    , stateReady: "Ready for pickup"
    , statePickedUp: "Picked up"
    , stateRejected: "Rejected / Expired"
    , stateRefundPending: "Refund in progress"
    , stateRefunded: "Refunded"
    , stateRefundRefused: "Refund refused"
    , profileHeading: "Profile"
    , loginIntro: "Sign in with a 6-digit code sent to your email — no passwords."
    , sendCodeBtn: "Send login code"
    , codeSentNotice: "A one-time code was sent to your email (valid for 10 minutes)."
    , codeLabel: "6-digit code"
    , codePlaceholder: "123456"
    , verifyCodeBtn: "Sign in"
    , logoutBtn: "Sign out"
    , signedInAs: "Signed in as "
    , yourOrdersHeading: "Your orders"
    , noOrdersYet: "No orders yet."
    , legacyOrdersHeading: "Archived WordPress orders"
    , openOrder: "View"
    , openAdmin: "Open Admin Panel"
    , adminHeading: "Admin Panel"
    , adminLoginRequired: "Please sign in from Profile to access admin tools."
    , adminForbidden: "This account does not have admin permissions."
    , tabOrders: "Orders"
    , tabAlerts: "Alerts"
    , tabShopSales: "In-Shop Sales"
    , tabDiscogs: "Discogs Import"
    , tabWordPress: "WordPress Import"
    , tabDrafts: "Drafts"
    , refreshBtn: "Refresh"
    , markReadyBtn: "Mark Ready"
    , markPickedUpBtn: "Mark Picked Up"
    , cancelOrderBtn: "Cancel & Refund"
    , restockCheckbox: "Restock items"
    , soldInShopBtn: "Sold in shop (-1)"
    , onlineReservedPrefix: "Reserved online: "
    , alertsHeading: "Shop alerts"
    , failedOutboxHeading: "Failed emails"
    , stuckOrdersHeading: "Stuck orders"
    , allClear: "All clear."
    , discogsFoldersHeading: "Discogs folders"
    , startImportBtn: "Start import"
    , discogsRunsHeading: "Import runs"
    , wordpressHeading: "WordPress / WooCommerce Migration"
    , wordpressNotConfigured: "WordPress API credentials are not configured."
    , cancelRunBtn: "Cancel"
    , draftsHeading: "Imported drafts"
    , noDrafts: "No drafts waiting for review."
    , sameReleaseWarning: "Another copy of this release already exists in the shop"
    , saveDraftBtn: "Save draft"
    , publishDraftBtn: "Publish"
    , priceRequiredHint: "Set a positive price (> 0) before publishing."
    , categoriesInputHint: "Categories (comma-separated)"
    }
