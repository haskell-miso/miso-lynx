{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- | What the landing page and the docs share: the page around them (head,
-- top bar, footer), inline markup, and highlighted code samples.
-----------------------------------------------------------------------------
module Site.Kit where
-----------------------------------------------------------------------------
import           Data.Char (isAlpha, isAlphaNum, isDigit, isSpace, isUpper)
import           Data.List (isPrefixOf)
-----------------------------------------------------------------------------
import           Miso (View, text)
import qualified Miso.Html.Element as H
import qualified Miso.Html.Property as P
import           Miso.Property (textProp)
import           Miso.String (MisoString, ms)
-----------------------------------------------------------------------------
type Html = View () () () ()
-----------------------------------------------------------------------------
-- | The way from a page to the site's root: "", "../" or "../../".  Every
-- link within the site starts with it, so the site works under any path.
type Root = MisoString
-----------------------------------------------------------------------------
-- | A code sample of samples/, by its file name.
type Samples = String -> String
-----------------------------------------------------------------------------
site, repo, misoRepo, misoSite, cliSite, lynxSite, lynxTalk, installCommand :: MisoString
site = "https://lynx.haskell-miso.org/"
repo = "https://github.com/haskell-miso/miso-lynx"
misoRepo = "https://github.com/dmjio/miso"
misoSite = "https://haskell-miso.org"
cliSite = "https://cli.haskell-miso.org"
lynxSite = "https://lynxjs.org"
-- the talk haskell-miso.org links to, from where it starts
lynxTalk = "https://youtu.be/l2dByiwiQcM?t=1712"
installCommand = "curl -fsSL https://haskell-miso.org/download | sh"
-----------------------------------------------------------------------------
-- * Inline markup
-----------------------------------------------------------------------------
c :: MisoString -> Html
c s = H.code_ [] [ text s ]
-----------------------------------------------------------------------------
b :: MisoString -> Html
b s = H.strong_ [] [ text s ]
-----------------------------------------------------------------------------
em :: MisoString -> Html
em s = H.em_ [] [ text s ]
-----------------------------------------------------------------------------
a :: MisoString -> MisoString -> Html
a href label = H.a_ [ P.href_ href ] [ text label ]
-----------------------------------------------------------------------------
-- | The two threads, each in its colour wherever it is named.
bts, mts :: Html
bts = H.span_ [ P.class_ "th th-bts" ] [ "background thread" ]
mts = H.span_ [ P.class_ "th th-mts" ] [ "main thread" ]
-----------------------------------------------------------------------------
-- * The page
-----------------------------------------------------------------------------
-- | A page: its place (for the canonical URL), title, description, the
-- class of its body, and what is between the top bar and the footer.
shell :: Root -> MisoString -> MisoString -> MisoString -> MisoString -> [Html] -> [Html]
shell root path title description cls body =
  [ H.doctype_
  , H.html_ [ P.lang_ "en" ]
    [ H.head_ []
      [ H.meta_ [ P.charset_ "utf-8" ]
      , H.meta_ [ P.name_ "viewport", P.content_ "width=device-width, initial-scale=1" ]
      , H.title_ [] [ text title ]
      , H.meta_ [ P.name_ "description", P.content_ description ]
      , H.link_ [ P.rel_ "canonical", P.href_ (site <> path) ]
      , H.meta_ [ textProp "property" "og:title", P.content_ title ]
      , H.meta_ [ textProp "property" "og:description", P.content_ description ]
      , H.meta_ [ textProp "property" "og:url", P.content_ (site <> path) ]
      , H.meta_ [ textProp "property" "og:type", P.content_ "website" ]
      , H.meta_ [ textProp "property" "og:site_name", P.content_ "miso for LynxJS" ]
      -- the picture of a shared link: static/og-image.png, by its full URL
      , H.meta_ [ textProp "property" "og:image", P.content_ (site <> "og-image.png") ]
      , H.meta_ [ textProp "property" "og:image:type", P.content_ "image/png" ]
      , H.meta_ [ textProp "property" "og:image:width", P.content_ "1200" ]
      , H.meta_ [ textProp "property" "og:image:height", P.content_ "630" ]
      , H.meta_ [ textProp "property" "og:image:alt", P.content_ "miso and LynxJS: native mobile apps, written in Haskell, for iOS, Android and HarmonyOS." ]
      , H.meta_ [ P.name_ "twitter:card", P.content_ "summary_large_image" ]
      , H.meta_ [ P.name_ "twitter:site", P.content_ "@haskell_miso" ]
      -- haskell-miso.org's icons
      , H.link_ [ P.rel_ "icon", P.href_ (root <> "favicon.svg"), P.type_ "image/svg+xml" ]
      , H.link_ [ P.rel_ "icon", P.href_ (root <> "favicon-32.png"), P.type_ "image/png", textProp "sizes" "32x32" ]
      , H.link_ [ P.rel_ "apple-touch-icon", P.href_ (root <> "apple-touch-icon.png"), textProp "sizes" "180x180" ]
      , H.link_ [ P.rel_ "preconnect", P.href_ "https://fonts.googleapis.com" ]
      , H.link_ [ P.rel_ "preconnect", P.href_ "https://fonts.gstatic.com", textProp "crossorigin" "" ]
      , H.link_
        [ P.rel_ "stylesheet"
        , P.href_ "https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700;800&family=JetBrains+Mono:wght@400;500;600&display=swap"
        ]
      , H.link_ [ P.rel_ "stylesheet", P.href_ (root <> "style.css") ]
      -- the theme someone chose, before the page is drawn
      , H.script_ [ P.src_ (root <> "theme.js") ] ""
      ]
    , H.body_ [ P.class_ cls ]
      ( topbar root : body ++
      [ footer root
      , H.script_ [ P.src_ (root <> "site.js"), textProp "defer" "" ] ""
      ] )
    ]
  ]
-----------------------------------------------------------------------------
topbar :: Root -> Html
topbar root =
  H.header_ [ P.class_ "topbar" ]
  [ H.a_ [ P.class_ "brand", P.href_ (if root == "" then "./" else root) ]
    [ H.span_ [ P.class_ "mark" ] []  -- miso's lambda
    , H.span_ [] [ "miso" ]
    , H.span_ [ P.class_ "brand-for" ] [ "for", H.span_ [ P.class_ "lynx-mark" ] [], "LynxJS" ]
    ]
  , H.nav_ [ textProp "aria-label" "Site" ]
    [ H.a_ [ P.href_ (root <> "docs/") ] [ "Docs" ]
    , H.a_ [ P.class_ "wide", P.href_ (root <> "docs/dual-thread/") ] [ "Threads" ]
    , H.a_ [ P.class_ "wide", P.href_ (root <> "api/#/Miso.Native") ] [ "API" ]
    , H.a_ [ P.class_ "icon-link", P.href_ repo, textProp "aria-label" "GitHub" ] [ H.span_ [ P.class_ "github" ] [] ]
    -- shown by site.js; dark and light follow the system until it is used
    , H.button_
      [ P.class_ "theme-toggle", P.type_ "button", textProp "aria-label" "Switch between dark and light"
      , textProp "hidden" ""
      ]
      [ H.span_ [ P.class_ "theme-dot" ] [] ]
    ]
  ]
-----------------------------------------------------------------------------
footer :: Root -> Html
footer root =
  H.footer_ [ P.class_ "footer" ]
  [ H.div_ [ P.class_ "footer-in" ]
    [ H.div_ [ P.class_ "footer-about" ]
      [ H.p_ [ P.class_ "footer-marks" ]
        [ H.img_ [ P.src_ (root <> "lambda.svg"), P.alt_ "miso", P.width_ "30", P.height_ "30" ]
        , H.span_ [ P.class_ "lynx-mark", textProp "role" "img", textProp "aria-label" "LynxJS" ] []
        ]
      , H.p_ [] [ "This site is made with miso: a native program, built with the miso CLI, that renders these pages to HTML." ]
      , H.p_ [ P.class_ "fine" ] [ "miso is BSD-3 licensed. LynxJS is a project of the LynxJS authors." ]
      ]
    , column "This site"
        [ (root <> "docs/", "Docs")
        , (root <> "docs/quick-start/", "Quick start")
        , (root <> "docs/dual-thread/", "The two threads")
        , (repo, "GitHub")
        ]
    , column "miso"
        [ (misoSite, "haskell-miso.org")
        , (cliSite, "The miso CLI")
        , ("https://supabase.haskell-miso.org", "supabase-miso")
        , (root <> "api/#/Miso.Native", "Miso.Native API")
        ]
    , column "LynxJS"
        [ (lynxSite, "lynxjs.org")
        , ("https://lynxjs.org/guide/start/quick-start", "LynxJS quick start")
        , ("https://lynxjs.org/rspeedy", "Rspeedy")
        , (lynxTalk, "The talk, on YouTube")
        , ("https://github.com/lynx-family", "lynx-family")
        ]
    ]
  ]
  where
    column :: MisoString -> [(MisoString, MisoString)] -> Html
    column title links =
      H.nav_ [ textProp "aria-label" title ]
      ( H.h2_ [] [ text title ] : [ H.a_ [ P.href_ href ] [ text label ] | (href, label) <- links ] )
-----------------------------------------------------------------------------
-- * Code samples
-----------------------------------------------------------------------------
data Lang = Haskell | Yaml | Shell | Js | Json | Plain
  deriving Eq
-----------------------------------------------------------------------------
-- | A code sample, highlighted, under the name of its file if it has one,
-- with a button that copies it (site.js).
codeBlock :: Lang -> MisoString -> String -> Html
codeBlock lang file code =
  H.figure_ [ P.class_ (if file == "" then "code" else "code named") ]
  ( [ H.figcaption_ [] [ text file ] | file /= "" ] ++
  [ H.pre_ [] [ H.code_ [] (highlight lang (trimEnd code)) ]
  , H.button_
    [ P.class_ "copy", P.type_ "button", textProp "aria-label" "Copy", textProp "hidden" "" ]
    [ H.span_ [ P.class_ "icon" ] [] ]
  ] )
-----------------------------------------------------------------------------
trimEnd :: String -> String
trimEnd = reverse . dropWhile isSpace . reverse
-----------------------------------------------------------------------------
highlight :: Lang -> String -> [Html]
highlight lang code =
  [ if cls == "" then text (ms s) else H.span_ [ P.class_ cls ] [ text (ms s) ]
  | (cls, s) <- merge (tokens lang code) ]
  where
    merge ((x, s) : (y, t) : rest) | x == y = merge ((x, s ++ t) : rest)
    merge (t : rest) = t : merge rest
    merge [] = []
-----------------------------------------------------------------------------
-- | A sample's tokens: (class, text), with "" for plain text.  The Bool is
-- whether a comment or a prompt can start here: at the start, or after a
-- space.
tokens :: Lang -> String -> [(MisoString, String)]
tokens Plain code = [ ("", code) ]
tokens lang code = go True code
  where
    go _ [] = []
    go sol s@(ch : cs)
      | lang == Haskell, "{-" `isPrefixOf` s = let (x, y) = block s in ("tk-comment", x) : go False y
      | lang == Haskell, "--" `isPrefixOf` s = line "tk-comment" s
      | lang == Js, "//" `isPrefixOf` s = line "tk-comment" s
      | lang == Yaml || lang == Shell, ch == '#', sol = line "tk-comment" s
      | lang == Shell, sol, "$ " `isPrefixOf` s = ("tk-prompt", "$ ") : go True (drop 1 cs)
      | ch == '"' = string '"' cs
      | ch == '\'', lang == Js = string '\'' cs
      | isDigit ch = let (x, y) = span (\d -> isDigit d || d == '.') s in ("tk-num", x) : go False y
      | isAlpha ch || ch == '_' = let (w, y) = span ident s in (word w y, w) : go False y
      | lang == Haskell, ch `elem` ("=-><|:\\$.+*&" :: String) = ("tk-op", [ch]) : go False cs
      | otherwise = ("", [ch]) : go (isSpace ch) cs
    line cls s = let (x, y) = break (== '\n') s in (cls, x) : go True y
    block s = case s of
      '-' : '}' : rest -> ("-}", rest)
      x : rest -> let (p, q) = block rest in (x : p, q)
      [] -> ([], [])
    string q rest = let (x, y) = close rest in ("tk-str", q : x) : go False y
      where
        close ('\\' : x : r) = let (p, t) = close r in ('\\' : x : p, t)
        close (x : r)
          | x == q = ([x], r)
          | x == '\n' = ([], x : r)
          | otherwise = let (p, t) = close r in (x : p, t)
        close [] = ([], [])
    ident x = isAlphaNum x || x == '_' || (x == '\'' && lang == Haskell) || (x == '-' && (lang == Yaml || lang == Shell))
    word w rest = case lang of
      Haskell
        | w `elem` haskellWords -> "tk-kw"
        | isUpper (head w) -> "tk-type"
      Yaml | ':' : r <- rest, not ("//" `isPrefixOf` r) -> "tk-kw"
      Shell | w `elem` shellWords -> "tk-cmd"
      Js | w `elem` [ "import", "from", "export", "default", "const" ] -> "tk-kw"
      _ -> ""
    haskellWords =
      [ "module", "where", "import", "qualified", "as", "hiding", "data", "newtype", "type"
      , "instance", "class", "deriving", "case", "of", "let", "in", "do", "if", "then", "else", "static" ]
    shellWords =
      [ "miso", "curl", "cd", "sh", "open", "pod", "xcodegen", "ohpm", "hvigorw", "adb", "python3", "brew" ]
-----------------------------------------------------------------------------
