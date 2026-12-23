{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- | The landing page.
-----------------------------------------------------------------------------
module Site.Home (home) where
-----------------------------------------------------------------------------
import           Miso (text)
import qualified Miso.Html.Element as H
import qualified Miso.Html.Property as P
import           Miso.Property (textProp)
import           Miso.String (MisoString)
-----------------------------------------------------------------------------
import           Site.Docs (Page (..), pagePath)
import           Site.Kit
-----------------------------------------------------------------------------
description :: MisoString
description =
  "Build native iOS, Android and HarmonyOS apps in Haskell. miso components \
  \run on LynxJS's two threads, and the miso CLI builds them with MicroHs: one \
  \binary, with no GHC to install."
-----------------------------------------------------------------------------
home :: Samples -> [Page] -> [Html]
home s pages =
  shell "" "" "miso for LynxJS: native apps in Haskell" description "home"
  [ H.main_ []
    [ backdrop
    , hero
    , demo
    , pipeline
    , source s
    , threads s
    , run
    , docsIndex pages
    ]
  ]
-----------------------------------------------------------------------------
-- | Behind the hero and the demo, as on haskell-miso.org: a grid, lights
-- that run along its lines (amber across, cyan down), and two glows.  The
-- lines near the pointer light up (site.js).
backdrop :: Html
backdrop =
  H.div_ [ P.class_ "backdrop", textProp "aria-hidden" "true" ]
  ( [ H.div_ [ P.class_ "backdrop-grid" ] []
    , H.div_ [ P.class_ "backdrop-lit" ] []
    , H.div_ [ P.class_ "glow glow-miso" ] []
    , H.div_ [ P.class_ "glow glow-lynx" ] []
    ] ++
    [ H.span_ [ P.class_ ("spark spark-" <> n) ] [] | n <- [ "1", "2", "3", "4", "5", "6", "7", "8" ] ] )
-----------------------------------------------------------------------------
hero :: Html
hero =
  H.section_ [ P.class_ "hero" ]
  -- miso's lambda and LynxJS's mark; they lean towards the pointer (site.js)
  [ H.p_ [ P.class_ "lockup" ]
    [ H.span_ [ P.class_ "lockup-tilt" ]
      [ H.a_ [ P.class_ "tile tile-miso", P.href_ misoSite, P.title_ "haskell-miso.org", textProp "aria-label" "miso, at haskell-miso.org" ]
        [ H.img_ [ P.src_ "lambda.svg", P.alt_ "", P.width_ "44", P.height_ "44" ] ]
      , H.span_ [ P.class_ "lockup-and" ] [ "+" ]
      , H.a_ [ P.class_ "tile tile-lynx", P.href_ lynxSite, P.title_ "lynxjs.org", textProp "aria-label" "LynxJS, at lynxjs.org" ]
        [ H.span_ [ P.class_ "lynx-mark" ] [] ]
      ]
    ]
  , H.h1_ [] [ "Native mobile apps, written in Haskell." ]
  , H.ul_ [ P.class_ "platforms", textProp "aria-label" "Platforms" ]
    [ H.li_ [] [ H.span_ [ P.class_ "os os-apple" ] [], "iOS" ]
    , H.li_ [] [ H.span_ [ P.class_ "os os-android" ] [], "Android" ]
    , H.li_ [] [ H.span_ [ P.class_ "os os-harmony" ] [], "HarmonyOS" ]
    ]
  , H.p_ [ P.class_ "lede" ]
    [ "Write a miso component. ", a lynxSite "LynxJS", " draws it with native views, on two threads. \
      \The miso CLI builds it with MicroHs, so the whole toolchain is one binary." ]
  , codeBlock Shell "" "curl -fsSL https://haskell-miso.org/download | sh\nmiso new my-app --template lynx"
  , H.div_ [ P.class_ "actions" ]
    [ H.a_ [ P.class_ "button primary", P.href_ "docs/quick-start/" ] [ "Quick start" ]
    , H.a_ [ P.class_ "button", P.href_ "docs/" ] [ "Read the docs" ]
    , H.a_ [ P.class_ "button talk", P.href_ lynxTalk ]
      [ H.img_ [ P.src_ "youtube.svg", P.alt_ "", P.width_ "22", P.height_ "16" ], "Watch the LynxJS talk" ]
    ]
  ]
-----------------------------------------------------------------------------
-- | The template's counter, on both threads: a press on the phone sends
-- the action to the background thread, update runs there, and the patch
-- comes back (site.js plays it).
demo :: Html
demo =
  H.section_ [ P.class_ "demo", textProp "aria-label" "A counter, running on two threads" ]
  [ H.div_ [ P.class_ "duo" ]
    [ H.div_ [ P.class_ "lane lane-mts" ]
      [ H.p_ [ P.class_ "lane-name" ] [ H.span_ [ P.class_ "th th-mts" ] [ "Main thread" ], " draws" ]
      , H.div_ [ P.class_ "phone" ]
        [ H.div_ [ P.class_ "screen" ]
          [ H.div_ [ P.class_ "status", textProp "aria-hidden" "true" ]
            [ H.span_ [ P.class_ "status-time" ] [ "9:41" ]
            , H.span_ [ P.class_ "island" ] []
            , H.span_ [ P.class_ "status-icons" ] []
            ]
          , H.p_ [ P.class_ "app-title" ] [ "my-app" ]
          , H.button_ [ P.class_ "app-button plus", P.type_ "button", textProp "data-action" "AddOne", textProp "aria-label" "Add one" ] [ "+" ]
          , H.p_ [ P.class_ "app-count", textProp "aria-live" "polite" ] [ "0" ]
          , H.button_ [ P.class_ "app-button minus", P.type_ "button", textProp "data-action" "SubtractOne", textProp "aria-label" "Subtract one" ] [ "-" ]
          , H.span_ [ P.class_ "home-bar" ] []
          ]
        ]
      ]
    , H.div_ [ P.class_ "wire", textProp "aria-hidden" "true" ]
      [ H.div_ [ P.class_ "track track-out" ]
        [ H.span_ [ P.class_ "track-name" ] [ "action" ]
        , H.span_ [ P.class_ "packet" ] []
        ]
      , H.div_ [ P.class_ "track track-back" ]
        [ H.span_ [ P.class_ "track-name" ] [ "patch" ]
        , H.span_ [ P.class_ "packet" ] []
        ]
      ]
    , H.div_ [ P.class_ "lane lane-bts" ]
      [ H.p_ [ P.class_ "lane-name" ] [ H.span_ [ P.class_ "th th-bts" ] [ "Background thread" ], " thinks" ]
      , H.div_ [ P.class_ "logic" ]
        [ H.pre_ []
          [ H.code_ []
            [ H.span_ [ P.class_ "ln" ] ( highlight Haskell "import Miso.Lens (this, (+=), (-=))" )
            , H.span_ [ P.class_ "ln" ] [ " " ]
            , H.span_ [ P.class_ "ln" ] ( highlight Haskell "update_ = \\case" )
            , H.span_ [ P.class_ "ln", textProp "data-line" "AddOne" ] ( highlight Haskell "  AddOne      -> this += 1" )
            , H.span_ [ P.class_ "ln", textProp "data-line" "SubtractOne" ] ( highlight Haskell "  SubtractOne -> this -= 1" )
            ]
          ]
        , H.p_ [ P.class_ "model" ] [ "model ", H.span_ [ P.class_ "model-value" ] [ "0" ] ]
        ]
      ]
    ]
  , H.p_ [ P.class_ "demo-note" ]
    [ "Press a button on the phone. The action crosses to the background thread as JSON, "
    , c "update", " runs, and a patch comes back. Slowed down so you can follow it." ]
  ]
-----------------------------------------------------------------------------
-- | What miso build does, in order.
pipeline :: Html
pipeline =
  H.section_ [ P.class_ "band pipeline", P.id_ "build" ]
  [ H.h2_ [] [ "One command, from source to bundle" ]
  , H.p_ [ P.class_ "intro" ]
    [ c "miso build", " compiles your Haskell with MicroHs, bundles it with LynxJS's Rspeedy, and copies the \
      \result into the three apps. There is no GHC, Cabal or Nix involved." ]
  , H.ol_ [ P.class_ "stations" ]
    [ station "app/Main.hs" "You write" "A component: model, update, view."
    , station ".miso/lynx/index.js" "MicroHs compiles" "The compiler inside the miso tool, with emscripten."
    , station "dist/main.lynx.bundle" "Rspeedy bundles" "Once for each of LynxJS's two threads."
    , station "ios/  android/  harmony/" "miso copies" "Three apps, ready to build and launch."
    ]
  , H.p_ [ P.class_ "more" ] [ a "docs/build/" "How a build works" ]
  ]
  where
    station :: MisoString -> MisoString -> MisoString -> Html
    station file who what =
      H.li_ []
      [ H.h3_ [] [ text who ]
      , H.code_ [] [ text file ]
      , H.p_ [] [ text what ]
      ]
-----------------------------------------------------------------------------
-- | The files of a project, in tabs.
source :: Samples -> Html
source s =
  H.section_ [ P.class_ "band source", P.id_ "code" ]
  [ H.div_ [ P.class_ "split" ]
    [ H.div_ [ P.class_ "split-text" ]
      [ H.h2_ [] [ "A whole app in one file" ]
      , H.p_ []
        [ "This is the counter that ", c "miso new --template lynx", " gives you. If you have written miso for \
          \the web, three things are new." ]
      , H.dl_ [ P.class_ "points" ]
        [ H.dt_ [] [ c "view_", " and ", c "text_" ]
        , H.dd_ [] [ "LynxJS's elements, in place of ", c "div_", " and ", c "span_", ". Styles are inline, with ", c "Miso.CSS", "." ]
        , H.dt_ [] [ c "native nativeEvents" ]
        , H.dd_ [] [ "The entry point, in place of ", c "startApp defaultEvents", "." ]
        , H.dt_ [] [ c "static (mountStatic app)" ]
        , H.dd_ [] [ "Both threads mount the root, so it is passed by name and not by value." ]
        ]
      , H.p_ [ P.class_ "more" ] [ a "docs/first-component/" "Read it a piece at a time" ]
      ]
    , H.div_ [ P.class_ "tabs files", textProp "data-tabs" "file" ]
      [ file "app/Main.hs" Haskell "counter.hs"
      , file "miso.yml" Yaml "miso.yml"
      , file "lynx.config.mjs" Js "lynx.config.mjs"
      , file "package.json" Json "package.json"
      ]
    ]
  ]
  where
    file :: MisoString -> Lang -> String -> Html
    file name lang sample =
      H.section_ [ P.class_ "tab-panel", textProp "data-tab" name ]
      [ H.h4_ [ P.class_ "tab-name" ] [ text name ]
      , codeBlock lang "" (s sample)
      ]
-----------------------------------------------------------------------------
-- | A handler on each thread, side by side.
threads :: Samples -> Html
threads s =
  H.section_ [ P.class_ "band threads", P.id_ "threads" ]
  [ H.h2_ [] [ "Each handler picks its thread" ]
  , H.p_ [ P.class_ "intro" ]
    [ "LynxJS keeps logic and drawing on separate threads so that neither can hold up the other. miso runs on \
      \both. Handlers run on the background thread unless you ask for the main thread, one handler at a time." ]
  , H.div_ [ P.class_ "pair" ]
    [ H.article_ [ P.class_ "side side-bts" ]
      [ H.h3_ [] [ H.span_ [ P.class_ "th th-bts" ] [ "Background thread" ] ]
      , H.p_ []
        [ "The default. The action is sent over, ", c "update", " changes the model, and the diff comes back as \
          \a patch. Right for nearly everything." ]
      , codeBlock Haskell "" (s "tap-bts.hs")
      , H.ul_ []
        [ H.li_ [] [ c "update", ", effects and subscriptions" ]
        , H.li_ [] [ "The model, and all diffing" ]
        , H.li_ [] [ "Native modules: storage, clipboard, your own" ]
        ]
      ]
    , H.article_ [ P.class_ "side side-mts" ]
      [ H.h3_ [] [ H.span_ [ P.class_ "th th-mts" ] [ "Main thread" ] ]
      , H.p_ []
        [ "For a view that has to follow a finger. The handler runs where the screen is, in the same frame, and \
          \changes the element directly." ]
      , codeBlock Haskell "" (s "tap-mts.hs")
      , H.ul_ []
        [ H.li_ [] [ "The first frame, drawn before the other thread is up" ]
        , H.li_ [] [ c "MainThreadRef", " and ", c "eachFrame", ", for gestures" ]
        , H.li_ [] [ "Direct changes to an element's style" ]
        ]
      ]
    ]
  , H.p_ [ P.class_ "more" ] [ a "docs/dual-thread/" "How the two threads work together" ]
  ]
-----------------------------------------------------------------------------
-- | The three apps of a project.
run :: Html
run =
  H.section_ [ P.class_ "band run", P.id_ "run" ]
  [ H.div_ [ P.class_ "split" ]
    [ H.div_ [ P.class_ "split-text" ]
      [ H.h2_ [] [ "Three apps come with the project" ]
      , H.p_ []
        [ "The template includes an app for each platform, already set up to load the bundle. ", c "miso build"
        , " puts the bundle in each one. Build and launch them the way you would any app." ]
      , H.p_ [ P.class_ "more" ] [ a "docs/run/" "What each platform needs" ]
      ]
    , H.div_ [ P.class_ "tabs", textProp "data-tabs" "platform" ]
      [ platform "Android" "cd android\n./gradlew installDebug"
      , platform "iOS" "cd ios\nxcodegen generate\npod install\nopen MisoLynx.xcworkspace"
      , platform "HarmonyOS" "cd harmony\nohpm install --all\nhvigorw assembleHap --mode module -p product=default -p buildMode=debug --no-daemon"
      ]
    ]
  ]
  where
    platform :: MisoString -> String -> Html
    platform name commands =
      H.section_ [ P.class_ "tab-panel", textProp "data-tab" name ]
      [ H.h4_ [ P.class_ "tab-name" ] [ text name ]
      , codeBlock Shell "" commands
      ]
-----------------------------------------------------------------------------
-- | Every page of the docs, with its line.
docsIndex :: [Page] -> Html
docsIndex pages =
  H.section_ [ P.class_ "band index", P.id_ "docs" ]
  [ H.h2_ [] [ "The docs" ]
  , H.div_ [ P.class_ "index-groups" ]
    [ H.div_ []
      [ H.h3_ [] [ text g ]
      , H.ul_ []
        [ H.li_ [] [ H.a_ [ P.href_ (pagePath p) ] [ H.strong_ [] [ text (title p) ], H.span_ [] [ text (blurb p) ] ] ]
        | p <- pages, group p == g ]
      ]
    | g <- uniq (map group pages) ]
  ]
  where
    uniq (x : xs) = x : uniq (filter (/= x) xs)
    uniq [] = []
-----------------------------------------------------------------------------
