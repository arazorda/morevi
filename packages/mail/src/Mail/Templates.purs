-- | Pure bilingual (`Ka` / `En`) email renderer for Morevi.
-- | All copy lives in `Morevi.Language.Bilingual` records so a missing translation does not compile.
-- | Every user- or catalogue-supplied string is HTML-escaped before interpolation into HTML bodies.
module Mail.Templates
  ( EmailTemplate(..)
  , LoginCodeEmail
  , OrderConfirmedEmailData
  , OrderItemSummary
  , OrderReadyEmailData
  , OrderRefundedEmailData
  , RenderedEmail
  , ShopAlertEmailData
  , defaultPickupNote
  , escapeHtml
  , renderEmail
  , renderLoginCode
  , renderOrderConfirmed
  , renderOrderReady
  , renderOrderRefunded
  , renderShopAlert
  , safeHref
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), Replacement(..), joinWith, replaceAll, toLower, trim)
import Data.String.CodeUnits as CodeUnits
import Morevi.Language (Bilingual, Language, inLanguage, languageCode)
import Morevi.Money (Money, formatGel)
import Morevi.Order (AlertKind(..))

type RenderedEmail =
  { subject :: String
  , html :: String
  , text :: String
  }

type OrderItemSummary =
  { title :: String
  , quantity :: Int
  , unitPrice :: Money
  , lineTotal :: Money
  }

type LoginCodeEmail =
  { language :: Language
  , code :: String
  }

type OrderConfirmedEmailData =
  { language :: Language
  , orderNumber :: String
  , items :: Array OrderItemSummary
  , total :: Money
  , orderUrl :: String
  , pickupNote :: Maybe (Bilingual String)
  }

type OrderReadyEmailData =
  { language :: Language
  , orderNumber :: String
  , orderUrl :: String
  , pickupNote :: Maybe (Bilingual String)
  }

type OrderRefundedEmailData =
  { language :: Language
  , orderNumber :: String
  , amount :: Money
  , orderUrl :: String
  }

type ShopAlertEmailData =
  { language :: Language
  , kind :: AlertKind
  , orderNumber :: Maybe String
  , detail :: String
  }

data EmailTemplate
  = LoginCode LoginCodeEmail
  | OrderConfirmed OrderConfirmedEmailData
  | OrderReady OrderReadyEmailData
  | OrderRefunded OrderRefundedEmailData
  | ShopAlert ShopAlertEmailData

derive instance Eq EmailTemplate

instance Show EmailTemplate where
  show = case _ of
    LoginCode r -> "(LoginCode " <> show r <> ")"
    OrderConfirmed r -> "(OrderConfirmed " <> show r <> ")"
    OrderReady r -> "(OrderReady " <> show r <> ")"
    OrderRefunded r -> "(OrderRefunded " <> show r <> ")"
    ShopAlert r -> "(ShopAlert " <> show r <> ")"

type Copy =
  { brand :: Bilingual String
  , footer :: Bilingual String
  , loginSubject :: Bilingual String
  , loginHeading :: Bilingual String
  , loginIntro :: Bilingual String
  , loginValidity :: Bilingual String
  , loginIgnore :: Bilingual String
  , confirmedSubjectPrefix :: Bilingual String
  , confirmedHeading :: Bilingual String
  , confirmedIntro :: Bilingual String
  , orderNumberLabel :: Bilingual String
  , itemColumn :: Bilingual String
  , qtyColumn :: Bilingual String
  , priceColumn :: Bilingual String
  , totalLabel :: Bilingual String
  , pickupHeading :: Bilingual String
  , viewOrderLabel :: Bilingual String
  , readySubjectPrefix :: Bilingual String
  , readyHeading :: Bilingual String
  , readyIntro :: Bilingual String
  , refundedSubjectPrefix :: Bilingual String
  , refundedHeading :: Bilingual String
  , refundedIntro :: Bilingual String
  , refundedAmountLabel :: Bilingual String
  , alertSubjectPrefix :: Bilingual String
  , alertHeading :: Bilingual String
  , alertKindLabel :: Bilingual String
  , alertDetailLabel :: Bilingual String
  , alertRefundRefused :: Bilingual String
  , alertEmailFailed :: Bilingual String
  , alertAmountMismatch :: Bilingual String
  , alertBankWaitTooLong :: Bilingual String
  }

copy :: Copy
copy =
  { brand:
      { ka: "Morevi"
      , en: "Morevi"
      }
  , footer:
      { ka: "Morevi — ფირფიტების მაღაზია"
      , en: "Morevi — Record Shop"
      }
  , loginSubject:
      { ka: "Morevi-ში შესვლის კოდი"
      , en: "Your Morevi login code"
      }
  , loginHeading:
      { ka: "შესვლის ერთჯერადი კოდი"
      , en: "Your sign-in code"
      }
  , loginIntro:
      { ka: "გამოიყენეთ ეს კოდი Morevi-ში შესასვლელად:"
      , en: "Use this code to sign in to Morevi:"
      }
  , loginValidity:
      { ka: "კოდი მოქმედებს 10 წუთის განმავლობაში და გამოიყენება მხოლოდ ერთხელ."
      , en: "This code is valid for 10 minutes and can only be used once."
      }
  , loginIgnore:
      { ka: "თუ ეს მოთხოვნა თქვენ არ გაგიგზავნიათ, შეგიძლიათ ეს წერილი უგულებელყოთ."
      , en: "If you did not request this code, you can safely ignore this email."
      }
  , confirmedSubjectPrefix:
      { ka: "შეკვეთა დადასტურებულია"
      , en: "Order confirmed"
      }
  , confirmedHeading:
      { ka: "მადლობა შეკვეთისთვის"
      , en: "Thank you for your order"
      }
  , confirmedIntro:
      { ka: "თქვენი გადახდა წარმატებით მიღებულია."
      , en: "Your payment has been received."
      }
  , orderNumberLabel:
      { ka: "შეკვეთის ნომერი"
      , en: "Order number"
      }
  , itemColumn:
      { ka: "ფირფიტა"
      , en: "Item"
      }
  , qtyColumn:
      { ka: "რაოდენობა"
      , en: "Qty"
      }
  , priceColumn:
      { ka: "ფასი"
      , en: "Price"
      }
  , totalLabel:
      { ka: "სულ"
      , en: "Total"
      }
  , pickupHeading:
      { ka: "წაღება მაღაზიიდან"
      , en: "Shop pickup"
      }
  , viewOrderLabel:
      { ka: "შეკვეთის ნახვა"
      , en: "View your order"
      }
  , readySubjectPrefix:
      { ka: "შეკვეთა მზადაა წასაღებად"
      , en: "Your order is ready for pickup"
      }
  , readyHeading:
      { ka: "თქვენი შეკვეთა მზადაა"
      , en: "Your order is ready for pickup"
      }
  , readyIntro:
      { ka: "თქვენი ფირფიტები მომზადებულია და გელოდებათ მაღაზიაში წასაღებად."
      , en: "Your records are packed and ready to collect at the shop."
      }
  , refundedSubjectPrefix:
      { ka: "თანხა დაბრუნებულია"
      , en: "Order refunded"
      }
  , refundedHeading:
      { ka: "შეკვეთის თანხა დაბრუნებულია"
      , en: "Your order has been refunded"
      }
  , refundedIntro:
      { ka: "თქვენი შეკვეთის თანხის დაბრუნება დასრულებულია."
      , en: "The refund for your order has been completed."
      }
  , refundedAmountLabel:
      { ka: "დაბრუნებული თანხა"
      , en: "Refunded amount"
      }
  , alertSubjectPrefix:
      { ka: "[Morevi გაფრთხილება]"
      , en: "[Morevi Alert]"
      }
  , alertHeading:
      { ka: "მაღაზიის ოპერაციული გაფრთხილება"
      , en: "Shop operations alert"
      }
  , alertKindLabel:
      { ka: "ტიპი"
      , en: "Alert"
      }
  , alertDetailLabel:
      { ka: "დეტალები"
      , en: "Details"
      }
  , alertRefundRefused:
      { ka: "თანხის დაბრუნებაზე ბანკმა უარი თქვა"
      , en: "Refund refused by bank"
      }
  , alertEmailFailed:
      { ka: "ელფოსტის გაგზავნა საბოლოოდ ვერ მოხერხდა"
      , en: "Email permanently failed"
      }
  , alertAmountMismatch:
      { ka: "გადახდის თანხის ან ვალუტის შეუსაბამობა"
      , en: "Payment amount or currency mismatch"
      }
  , alertBankWaitTooLong:
      { ka: "შეკვეთა 1 საათზე მეტია ბანკის პასუხს ელოდება"
      , en: "Order waiting 1 hour for bank"
      }
  }

defaultPickupNote :: Bilingual String
defaultPickupNote =
  { ka: "შეკვეთა გაიცემა მაღაზიაში. როგორც კი ფირფიტები მზად იქნება, გამოგიგზავნით შეტყობინებას."
  , en: "Orders are collected at the shop. We will email you as soon as your records are ready."
  }

defaultReadyPickupNote :: Bilingual String
defaultReadyPickupNote =
  { ka: "წასაღებად თან იქონიეთ შეკვეთის ნომერი."
  , en: "Please bring your order number when collecting your order."
  }

renderEmail :: EmailTemplate -> RenderedEmail
renderEmail = case _ of
  LoginCode d -> renderLoginCode d
  OrderConfirmed d -> renderOrderConfirmed d
  OrderReady d -> renderOrderReady d
  OrderRefunded d -> renderOrderRefunded d
  ShopAlert d -> renderShopAlert d

renderLoginCode :: LoginCodeEmail -> RenderedEmail
renderLoginCode { language, code } =
  let
    t = inLanguage language
    subject = t copy.loginSubject
    text = joinWith "\n\n"
      [ t copy.loginHeading
      , t copy.loginIntro <> "\n" <> code
      , t copy.loginValidity
      , t copy.loginIgnore
      , "--\n" <> t copy.footer
      ]
    html = wrapHtml language subject
      ( "<h1>" <> escapeHtml (t copy.loginHeading) <> "</h1>"
          <> "<p>"
          <> escapeHtml (t copy.loginIntro)
          <> "</p>"
          <> "<p style=\"font-size:28px;font-weight:700;letter-spacing:4px;margin:20px 0;\">"
          <> escapeHtml code
          <> "</p>"
          <> "<p>"
          <> escapeHtml (t copy.loginValidity)
          <> "</p>"
          <> "<p style=\"color:#555;\">"
          <> escapeHtml (t copy.loginIgnore)
          <> "</p>"
      )
  in
    { subject, html, text }

renderOrderConfirmed :: OrderConfirmedEmailData -> RenderedEmail
renderOrderConfirmed { language, orderNumber, items, total, orderUrl, pickupNote } =
  let
    t = inLanguage language
    note = t (fromMaybe defaultPickupNote pickupNote)
    subject = t copy.confirmedSubjectPrefix <> " — " <> orderNumber
    totalText = formatGelWithCurrency total
    itemRowsHtml = joinWith "" (map renderHtmlRow items)
    itemLinesText = joinWith "\n" (map renderTextRow items)
    text = joinWith "\n\n"
      ( [ t copy.confirmedHeading
        , t copy.confirmedIntro
        , t copy.orderNumberLabel <> ": " <> orderNumber
        ]
          <> (if Array.null items then [] else [ itemLinesText ])
          <>
            [ t copy.totalLabel <> ": " <> totalText
            , t copy.pickupHeading <> ": " <> note
            , t copy.viewOrderLabel <> ": " <> orderUrl
            , "--\n" <> t copy.footer
            ]
      )
    html = wrapHtml language subject
      ( "<h1>" <> escapeHtml (t copy.confirmedHeading) <> "</h1>"
          <> "<p>"
          <> escapeHtml (t copy.confirmedIntro)
          <> "</p>"
          <> "<p><strong>"
          <> escapeHtml (t copy.orderNumberLabel)
          <> ":</strong> "
          <> escapeHtml orderNumber
          <> "</p>"
          <> "<table style=\"width:100%;border-collapse:collapse;margin:16px 0;\">"
          <> "<thead><tr>"
          <> "<th style=\"text-align:left;border-bottom:1px solid #ddd;padding:8px 4px;\">"
          <> escapeHtml (t copy.itemColumn)
          <> "</th>"
          <> "<th style=\"text-align:right;border-bottom:1px solid #ddd;padding:8px 4px;\">"
          <> escapeHtml (t copy.qtyColumn)
          <> "</th>"
          <> "<th style=\"text-align:right;border-bottom:1px solid #ddd;padding:8px 4px;\">"
          <> escapeHtml (t copy.priceColumn)
          <> "</th>"
          <> "</tr></thead>"
          <> "<tbody>"
          <> itemRowsHtml
          <> "</tbody>"
          <> "<tfoot><tr>"
          <> "<td colspan=\"2\" style=\"text-align:right;font-weight:700;padding:10px 4px;border-top:1px solid #222;\">"
          <> escapeHtml (t copy.totalLabel)
          <> "</td>"
          <> "<td style=\"text-align:right;font-weight:700;padding:10px 4px;border-top:1px solid #222;\">"
          <> escapeHtml totalText
          <> "</td>"
          <> "</tr></tfoot></table>"
          <> "<p><strong>"
          <> escapeHtml (t copy.pickupHeading)
          <> ":</strong> "
          <> escapeHtml note
          <> "</p>"
          <> "<p><a href=\""
          <> safeHref orderUrl
          <> "\">"
          <> escapeHtml (t copy.viewOrderLabel)
          <> "</a></p>"
      )
  in
    { subject, html, text }
  where
  renderHtmlRow item =
    "<tr>"
      <> "<td style=\"padding:6px 4px;border-bottom:1px solid #eee;\">"
      <> escapeHtml item.title
      <> "</td>"
      <> "<td style=\"text-align:right;padding:6px 4px;border-bottom:1px solid #eee;\">"
      <> show item.quantity
      <> "</td>"
      <> "<td style=\"text-align:right;padding:6px 4px;border-bottom:1px solid #eee;\">"
      <> escapeHtml (formatGelWithCurrency item.lineTotal)
      <> "</td>"
      <> "</tr>"

  renderTextRow item =
    "- " <> item.title
      <> " x"
      <> show item.quantity
      <> " ("
      <> formatGelWithCurrency item.unitPrice
      <> ") = "
      <> formatGelWithCurrency item.lineTotal

renderOrderReady :: OrderReadyEmailData -> RenderedEmail
renderOrderReady { language, orderNumber, orderUrl, pickupNote } =
  let
    t = inLanguage language
    note = t (fromMaybe defaultReadyPickupNote pickupNote)
    subject = t copy.readySubjectPrefix <> " — " <> orderNumber
    text = joinWith "\n\n"
      [ t copy.readyHeading
      , t copy.readyIntro
      , t copy.orderNumberLabel <> ": " <> orderNumber
      , t copy.pickupHeading <> ": " <> note
      , t copy.viewOrderLabel <> ": " <> orderUrl
      , "--\n" <> t copy.footer
      ]
    html = wrapHtml language subject
      ( "<h1>" <> escapeHtml (t copy.readyHeading) <> "</h1>"
          <> "<p>"
          <> escapeHtml (t copy.readyIntro)
          <> "</p>"
          <> "<p><strong>"
          <> escapeHtml (t copy.orderNumberLabel)
          <> ":</strong> "
          <> escapeHtml orderNumber
          <> "</p>"
          <> "<p><strong>"
          <> escapeHtml (t copy.pickupHeading)
          <> ":</strong> "
          <> escapeHtml note
          <> "</p>"
          <> "<p><a href=\""
          <> safeHref orderUrl
          <> "\">"
          <> escapeHtml (t copy.viewOrderLabel)
          <> "</a></p>"
      )
  in
    { subject, html, text }

renderOrderRefunded :: OrderRefundedEmailData -> RenderedEmail
renderOrderRefunded { language, orderNumber, amount, orderUrl } =
  let
    t = inLanguage language
    amountText = formatGelWithCurrency amount
    subject = t copy.refundedSubjectPrefix <> " — " <> orderNumber
    text = joinWith "\n\n"
      [ t copy.refundedHeading
      , t copy.refundedIntro
      , t copy.orderNumberLabel <> ": " <> orderNumber
      , t copy.refundedAmountLabel <> ": " <> amountText
      , t copy.viewOrderLabel <> ": " <> orderUrl
      , "--\n" <> t copy.footer
      ]
    html = wrapHtml language subject
      ( "<h1>" <> escapeHtml (t copy.refundedHeading) <> "</h1>"
          <> "<p>"
          <> escapeHtml (t copy.refundedIntro)
          <> "</p>"
          <> "<p><strong>"
          <> escapeHtml (t copy.orderNumberLabel)
          <> ":</strong> "
          <> escapeHtml orderNumber
          <> "</p>"
          <> "<p><strong>"
          <> escapeHtml (t copy.refundedAmountLabel)
          <> ":</strong> "
          <> escapeHtml amountText
          <> "</p>"
          <> "<p><a href=\""
          <> safeHref orderUrl
          <> "\">"
          <> escapeHtml (t copy.viewOrderLabel)
          <> "</a></p>"
      )
  in
    { subject, html, text }

renderShopAlert :: ShopAlertEmailData -> RenderedEmail
renderShopAlert { language, kind, orderNumber, detail } =
  let
    t = inLanguage language
    kindLabel = t (alertTitle kind)
    subjectSuffix = case orderNumber of
      Nothing -> kindLabel
      Just num -> kindLabel <> " — " <> num
    subject = t copy.alertSubjectPrefix <> " " <> subjectSuffix
    orderLineText = case orderNumber of
      Nothing -> []
      Just num -> [ t copy.orderNumberLabel <> ": " <> num ]
    orderLineHtml = case orderNumber of
      Nothing -> ""
      Just num ->
        "<p><strong>" <> escapeHtml (t copy.orderNumberLabel) <> ":</strong> " <> escapeHtml num <> "</p>"
    text = joinWith "\n\n"
      ( [ t copy.alertHeading
        , t copy.alertKindLabel <> ": " <> kindLabel
        ]
          <> orderLineText
          <>
            [ t copy.alertDetailLabel <> ": " <> detail
            , "--\n" <> t copy.footer
            ]
      )
    html = wrapHtml language subject
      ( "<h1>" <> escapeHtml (t copy.alertHeading) <> "</h1>"
          <> "<p><strong>"
          <> escapeHtml (t copy.alertKindLabel)
          <> ":</strong> "
          <> escapeHtml kindLabel
          <> "</p>"
          <> orderLineHtml
          <> "<p><strong>"
          <> escapeHtml (t copy.alertDetailLabel)
          <> ":</strong> "
          <> escapeHtml detail
          <> "</p>"
      )
  in
    { subject, html, text }

alertTitle :: AlertKind -> Bilingual String
alertTitle = case _ of
  RefundRefusedAlert -> copy.alertRefundRefused
  EmailFailedAlert -> copy.alertEmailFailed
  AmountMismatchAlert -> copy.alertAmountMismatch
  BankWaitTooLongAlert -> copy.alertBankWaitTooLong

formatGelWithCurrency :: Money -> String
formatGelWithCurrency amount = formatGel amount <> " GEL"

wrapHtml :: Language -> String -> String -> String
wrapHtml language title bodyContent =
  let
    t = inLanguage language
  in
    "<!doctype html><html lang=\"" <> languageCode language <> "\">"
      <> "<head><meta charset=\"utf-8\"><title>"
      <> escapeHtml title
      <> "</title></head>"
      <> "<body style=\"font-family:-apple-system,BlinkMacSystemFont,'Segoe UI',sans-serif;color:#111;line-height:1.5;max-width:600px;margin:0 auto;padding:24px;\">"
      <> bodyContent
      <> "<hr style=\"border:none;border-top:1px solid #eee;margin:24px 0;\">"
      <> "<p style=\"font-size:12px;color:#666;\">"
      <> escapeHtml (t copy.footer)
      <> "</p></body></html>"

-- | Escapes HTML special characters (`&`, `<`, `>`, `"`, `'`) while preserving UTF-8 text.
escapeHtml :: String -> String
escapeHtml =
  replaceAll (Pattern "&") (Replacement "&amp;")
    >>> replaceAll (Pattern "<") (Replacement "&lt;")
    >>> replaceAll (Pattern ">") (Replacement "&gt;")
    >>> replaceAll (Pattern "\"") (Replacement "&quot;")
    >>> replaceAll (Pattern "'") (Replacement "&#39;")

-- | Allows only `https://` and `http://` links in HTML `href` attributes and escapes special chars.
safeHref :: String -> String
safeHref raw =
  let
    trimmed = trim raw
    lowered = toLower trimmed
  in
    if startsWith "https://" lowered || startsWith "http://" lowered then
      escapeHtml trimmed
    else
      "#"

startsWith :: String -> String -> Boolean
startsWith prefix str =
  CodeUnits.take (CodeUnits.length prefix) str == prefix
