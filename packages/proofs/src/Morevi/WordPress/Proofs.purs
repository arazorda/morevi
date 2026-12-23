-- | Lean theorems for Phase 5 pure WordPress / WooCommerce migration rules:
-- | product price/stock bounds, active-status publish guard, legacy order non-negative total,
-- | open-redirect safety (`//evil.com`, CR/LF), and concrete `morevi.ge` HTML/redirect examples.
module Morevi.WordPress.Proofs where

import Prelude

import Data.Maybe (Maybe(..))
import Morevi.Discogs (ProductStatus(..), RecordCondition(..))
import Morevi.Money (isValid, toTetri)
import Morevi.WordPress
  ( WpOrderSource
  , WpProductSource
  , buildProductRedirects
  , isSafeRedirectTarget
  , mapWpCustomer
  , mapWpOrder
  , mapWpProduct
  , normalizeRedirectPath
  , parseWpShortDescription
  , resolveWpPrice
  , resolveWpStock
  , splitArtistAndTitle
  )
import Proof (Theorem, by, holds, qed, theorem, (===), (==>))

safeRedirectRejectsProtocolRelative :: String -> Theorem
safeRedirectRejectsProtocolRelative rest =
  theorem (isSafeRedirectTarget ("//" <> rest) === false) qed

safeRedirectRejectsBackslash :: String -> Theorem
safeRedirectRejectsBackslash rest =
  theorem (isSafeRedirectTarget ("/\\" <> rest) === false) qed

safeRedirectRejectsEmpty :: Theorem
safeRedirectRejectsEmpty =
  theorem (isSafeRedirectTarget "" === false) qed

resolveWpPriceValid :: String -> String -> Theorem
resolveWpPriceValid p r =
  theorem (holds (isValid (resolveWpPrice p r))) qed

resolveWpStockNonNegative :: Boolean -> Maybe Int -> String -> Theorem
resolveWpStockNonNegative manage qty status =
  theorem (holds (resolveWpStock manage qty status >= 0))
    case manage of
      true -> case qty of
        Nothing -> qed
        Just _ -> qed
      false -> qed

mappedWpProductValidPriceAndStock :: WpProductSource -> Theorem
mappedWpProductValidPriceAndStock src =
  theorem
    ( let
        mapped = mapWpProduct src
      in
        holds (isValid mapped.price && mapped.stock >= 0)
    )
    ( by
        [ resolveWpPriceValid src.price src.regularPrice
        , resolveWpStockNonNegative src.manageStock src.stockQuantity src.stockStatus
        ]
    )

mappedWpProductActiveRequiresTitleAndPrice :: WpProductSource -> Theorem
mappedWpProductActiveRequiresTitleAndPrice src =
  theorem
    ( let
        mapped = mapWpProduct src
      in
        (mapped.status === ProductActive) ==> holds (mapped.title /= "" && toTetri mapped.price > 0)
    )
    qed

mappedWpOrderTotalNonNegative :: WpOrderSource -> Theorem
mappedWpOrderTotalNonNegative src =
  theorem
    ( let
        mapped = mapWpOrder src
      in
        holds (isValid mapped.total && mapped.totalTetri >= 0)
    )
    qed

-- | Concrete examples matching `morevi.ge`'s exact WooCommerce HTML & redirect rules.
wpExamples :: Boolean
wpExamples =
  let
    shortHtml =
      "ლეიბლი - One Little Indian / TPLP71\n"
        <> "წელი - 1997\n"
        <> "<table class=\"playlist\"><tbody>"
        <> "<tr class=\"tracklist_track track\">"
        <> "<td class=\"tracklist_track_pos\">A1</td>"
        <> "<td class=\"track\"><a href=\"https://www.youtube.com/watch?v=hunter123\" target=\"_blank\">Hunter 4:15</a></td>"
        <> "</tr>"
        <> "<tr class=\"tracklist_track track\">"
        <> "<td class=\"tracklist_track_pos\">A2</td>"
        <> "<td class=\"track\"><a href=\"javascript:alert(1)\">Bad Link</a></td>"
        <> "</tr>"
        <> "</tbody></table>\n"
        <> "მდგომარეობა <strong><span style=\"color: #339966\">ახალივით (NM)</span></strong>"
    parsed = parseWpShortDescription shortHtml
    redirects = buildProductRedirects
      { oldWpSlug: "bjork-homogenic"
      , permalinkPath: Just "https://morevi.ge/product/bjork-homogenic/"
      , finalSlug: "bjork-homogenic"
      , categories: [ { name: "Electronic", slug: "electronic" } ]
      }
  in
    parsed.label == "One Little Indian"
      && parsed.catno == "TPLP71"
      && parsed.year == Just 1997
      && parsed.condition == NearMint
      && parsed.tracks ==
        [ { position: "A1", title: "Hunter", duration: "4:15", trackType: Just "track", youtubeUrl: Just "https://www.youtube.com/watch?v=hunter123" }
        , { position: "A2", title: "Bad Link", duration: "", trackType: Just "track", youtubeUrl: Nothing }
        ]
      && splitArtistAndTitle "Björk - Homogenic" == { artist: "Björk", title: "Homogenic" }
      && splitArtistAndTitle "Aphex Twin — Selected Ambient Works" == { artist: "Aphex Twin", title: "Selected Ambient Works" }
      && normalizeRedirectPath "https://morevi.ge/product/bjork-homogenic/?ref=ig" == "/product/bjork-homogenic"
      && normalizeRedirectPath "/en/shop///" == "/en/shop"
      && normalizeRedirectPath "/" == "/"
      && isSafeRedirectTarget "/records/bjork-homogenic"
      && not (isSafeRedirectTarget "//evil.com/phish")
      && not (isSafeRedirectTarget "/records/a\r\nX-Injected: 1")
      && redirects ==
        [ { oldPath: "/product/bjork-homogenic", newPath: "/records/bjork-homogenic", statusCode: 301 }
        , { oldPath: "/en/product/bjork-homogenic", newPath: "/en/records/bjork-homogenic", statusCode: 301 }
        , { oldPath: "/product-category/electronic", newPath: "/?category=electronic", statusCode: 301 }
        , { oldPath: "/en/product-category/electronic", newPath: "/en?category=electronic", statusCode: 301 }
        ]
      && mapWpCustomer { legacyWpId: 5, email: "  Nino@Morevi.GE ", firstName: "Nino", lastName: "K.", phone: " +995555 " }
        == Just { legacyWpId: 5, email: "nino@morevi.ge", name: "Nino K.", phone: "+995555" }
      && mapWpCustomer { legacyWpId: 6, email: "not-an-email", firstName: "X", lastName: "", phone: "" }
        == Nothing

wpExamplesHold :: Theorem
wpExamplesHold = theorem (holds wpExamples) qed
