{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- | The docs: what a page is made of, and the page around it (the sidebar,
-- the list of its sections, and the pages before and after).
-----------------------------------------------------------------------------
module Site.Docs where
-----------------------------------------------------------------------------
import           Data.Char (isAlphaNum, toLower)
-----------------------------------------------------------------------------
import           Miso (text)
import qualified Miso.Html.Element as H
import qualified Miso.Html.Property as P
import           Miso.Property (textProp)
import           Miso.String (MisoString, ms)
-----------------------------------------------------------------------------
import           Site.Kit
-----------------------------------------------------------------------------
-- | A page of the docs.  The first page's slug is "": it is docs/ itself.
data Page = Page
  { slug :: String
  , group :: MisoString  -- ^ its heading in the sidebar
  , title :: MisoString
  , blurb :: MisoString  -- ^ one line: the description, and the index's
  , body :: [Block]
  }
-----------------------------------------------------------------------------
data Thread = Bts | Mts | Both
  deriving Eq
-----------------------------------------------------------------------------
data Block
  = Lead [Html]
  | Para [Html]
  | H2 String
  | H3 String
  | Code Lang MisoString String        -- ^ language, file name (or ""), code
  | Note [Html]
  | Warn [Html]
  | List [[Html]]
  | Steps [(String, [Block])]          -- ^ a sequence: numbered
  | Api [(MisoString, Thread, [Html])] -- ^ a name, where it runs, what it does
  | Table [MisoString] [[[Html]]]
  | Tabs MisoString [(MisoString, [Block])]  -- ^ a group (tabs of a group switch together)
-----------------------------------------------------------------------------
-- | Where a page is, from the site's root.
pagePath :: Page -> MisoString
pagePath p = if slug p == "" then "docs/" else "docs/" <> ms (slug p) <> "/"
-----------------------------------------------------------------------------
-- | The id of a heading: its words, with dashes.
anchor :: String -> String
anchor = dashes . map toLower
  where
    dashes s = case dropWhile (not . isAlphaNum) s of
      [] -> []
      s' -> let (w, rest) = span isAlphaNum s' in
            w ++ (if null (dropWhile (not . isAlphaNum) rest) then "" else "-") ++ dashes rest
-----------------------------------------------------------------------------
-- | A page of the docs, among the others.
docPage :: [Page] -> Page -> [Html]
docPage pages page =
  shell root (pagePath page) (title page <> " | miso for LynxJS") (blurb page) "docs"
  [ H.div_ [ P.class_ "doc-layout" ]
    [ sidebar
    , H.main_ [ P.class_ "doc" ]
      ( H.p_ [ P.class_ "doc-group" ] [ text (group page) ]
      : H.h1_ [] [ text (title page) ]
      : concatMap block (body page)
      ++ [ pager ] )
    , onThisPage
    ]
  ]
  where
    root = if slug page == "" then "../" else "../../"
    to p = root <> pagePath p

    sidebar =
      H.aside_ [ P.class_ "sidebar" ]
      -- a list that opens, where the page is narrow (site.js closes it there)
      [ H.details_ [ P.class_ "sidebar-in", textProp "open" "" ]
        ( H.summary_ [] [ text (title page) ]
        : [ H.nav_ [ textProp "aria-label" g ]
            ( H.h2_ [] [ text g ]
            : [ H.a_ ( P.href_ (to p) : [ textProp "aria-current" "page" | slug p == slug page ] ) [ text (title p) ]
              | p <- pages, group p == g ] )
          | g <- groups ] ++
          -- what miso docs wrote (api.sh)
          [ H.nav_ [ textProp "aria-label" "API reference" ]
            [ H.h2_ [] [ "API reference" ]
            , H.a_ [ P.href_ (root <> "api/#/Miso.Native") ] [ "Miso.Native" ]
            , H.a_ [ P.href_ (root <> "api/") ] [ "Every module of miso" ]
            ]
          ] )
      ]
    groups = uniq (map group pages)
    uniq (x : xs) = x : uniq (filter (/= x) xs)
    uniq [] = []

    onThisPage =
      H.aside_ [ P.class_ "toc" ]
      [ H.nav_ [ textProp "aria-label" "On this page" ]
        ( H.h2_ [] [ "On this page" ]
        : [ H.a_ [ P.href_ ("#" <> ms (anchor t)) ] [ text (ms t) ] | H2 t <- body page ] )
      | not (null [ () | H2 _ <- body page ]) ]

    pager =
      H.nav_ [ P.class_ "pager", textProp "aria-label" "Pages" ]
      ( [ H.a_ [ P.class_ "prev", P.href_ (to p) ] [ H.span_ [] [ "Previous" ], text (title p) ] | Just p <- [before] ] ++
        [ H.a_ [ P.class_ "next", P.href_ (to p) ] [ H.span_ [] [ "Next" ], text (title p) ] | Just p <- [after] ] )
    before = lastOf (takeWhile ((/= slug page) . slug) pages)
    after = case drop 1 (dropWhile ((/= slug page) . slug) pages) of
      p : _ -> Just p
      [] -> Nothing
    lastOf [] = Nothing
    lastOf xs = Just (last xs)
-----------------------------------------------------------------------------
block :: Block -> [Html]
block blk = case blk of
  Lead xs -> [ H.p_ [ P.class_ "lead" ] xs ]
  Para xs -> [ H.p_ [] xs ]
  H2 t -> [ heading H.h2_ t ]
  H3 t -> [ heading H.h3_ t ]
  Code lang file code -> [ codeBlock lang file code ]
  Note xs -> [ H.aside_ [ P.class_ "callout note" ] [ H.p_ [] xs ] ]
  Warn xs -> [ H.aside_ [ P.class_ "callout warn" ] [ H.p_ [] xs ] ]
  List items -> [ H.ul_ [] [ H.li_ [] xs | xs <- items ] ]
  Steps steps ->
    [ H.ol_ [ P.class_ "steps" ]
      [ H.li_ [] ( H.h3_ [ P.id_ (ms (anchor t)) ] [ text (ms t) ] : concatMap block blocks ) | (t, blocks) <- steps ]
    ]
  Api entries ->
    [ H.dl_ [ P.class_ "api" ]
      ( concat
        [ [ H.dt_ [] ( H.code_ [] [ text name ] : thread th ), H.dd_ [] about ]
        | (name, th, about) <- entries ] )
    ]
  Table heads rows ->
    [ H.div_ [ P.class_ "table" ]
      [ H.table_ []
        [ H.thead_ [] [ H.tr_ [] [ H.th_ [] [ text h ] | h <- heads ] ]
        , H.tbody_ [] [ H.tr_ [] [ H.td_ [] cell | cell <- row ] | row <- rows ]
        ]
      ]
    ]
  Tabs name tabs ->
    -- every panel shows, under its name, until site.js makes them tabs
    [ H.div_ [ P.class_ "tabs", textProp "data-tabs" name ]
      [ H.section_ [ P.class_ "tab-panel", textProp "data-tab" label ]
        ( H.h4_ [ P.class_ "tab-name" ] [ text label ] : concatMap block blocks )
      | (label, blocks) <- tabs ]
    ]
  where
    heading el t =
      el [ P.id_ (ms (anchor t)) ]
      [ H.a_ [ P.href_ ("#" <> ms (anchor t)) ] [ text (ms t) ] ]
    thread Bts = [ bts ]
    thread Mts = [ mts ]
    thread Both = []
-----------------------------------------------------------------------------
