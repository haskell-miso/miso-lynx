{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- | The pages of the docs, in the order of the sidebar.  The code samples
-- are the files of samples/.
-----------------------------------------------------------------------------
module Site.Pages (pages) where
-----------------------------------------------------------------------------
import           Miso.String (MisoString)
-----------------------------------------------------------------------------
import           Site.Docs
import           Site.Kit
-----------------------------------------------------------------------------
pages :: Samples -> [Page]
pages s =
  [ introduction
  , quickStart
  , firstComponent s
  , project s
  , building
  , running
  , microhs s
  , dualThread
  , staticMounting s
  , events s
  , effects s
  , mainThreadState s
  , platformApis s
  ]
-----------------------------------------------------------------------------
start, concepts :: MisoString
start = "Get started"
concepts = "Threads"
-----------------------------------------------------------------------------
-- | A link to another page of the docs, from a page that is not docs/.
-- (docs/ itself links with 'here'.)
doc :: MisoString -> MisoString -> Html
doc to label = a ("../" <> to <> "/") label
-----------------------------------------------------------------------------
sh :: String -> Block
sh = Code Shell ""
-----------------------------------------------------------------------------
introduction :: Page
introduction = Page
  { slug = ""
  , group = start
  , title = "miso for LynxJS"
  , blurb = "Write a miso component in Haskell and run it as a native app on iOS, Android and HarmonyOS, built with MicroHs."
  , body =
    [ Lead
      [ "miso is a Haskell framework for building interfaces out of components: a model, a function that updates it, \
        \and a function that draws it. ", a lynxSite "LynxJS", " is an engine that draws native views on iOS, Android \
        \and HarmonyOS. Put together, the component you would write for a web page becomes an app on a phone." ]
    , Para
      [ "These docs cover one way of building that app: the ", a cliSite "miso CLI", ", a single binary with the \
        \MicroHs compiler inside it. There is no GHC, Cabal or Nix to install. One command, ", c "miso build"
      , ", takes the project from Haskell source to a bundle that the three apps load." ]
    , H2 "What stays the same"
    , Para
      [ "Almost everything. A component is still ", c "component model update view", ". Effects, lenses, \
        \subscriptions, the virtual DOM and its diffing, and event delegation all work as they do in the browser. \
        \If you have written miso for the web, you already know most of this." ]
    , H2 "What is different"
    , Table [ "", "In the browser", "On LynxJS" ]
      [ [ [ "Elements" ], [ c "div_", ", ", c "span_" ], [ c "view_", ", ", c "text_" ] ]
      , [ [ "Entry point" ], [ c "startApp defaultEvents" ], [ c "native nativeEvents" ] ]
      , [ [ "A press" ], [ c "onClick" ], [ c "onTap" ] ]
      , [ [ "Drawing" ], [ "the DOM" ], [ "LynxJS's ", a "https://lynxjs.org/api/engine/element-api" "element API" ] ]
      , [ [ "Threads" ], [ "one" ], [ "two" ] ]
      ]
    , Para
      [ "The last row is the one that matters. LynxJS runs an app on a ", bts, ", where your logic lives, and a ", mts
      , ", which owns the screen. miso runs on both and keeps them in step. Most of the time you can ignore this. \
        \When you cannot, for a drag that has to follow a finger with no lag, the second half of these docs \
        \explains what to reach for." ]
    , H2 "Where to go next"
    , List
      [ [ a "quick-start/" "Quick start", ": install the tool, make a project, and run it on a device." ]
      , [ a "first-component/" "Your first component", ": the counter the template gives you, a piece at a time." ]
      , [ a "dual-thread/" "The two threads", ": what runs where, and what crosses between them." ]
      , [ a "../api/#/Miso.Native" "Miso.Native", ": the API reference, written by ", c "miso docs", "." ]
      ]
    ]
  }
-----------------------------------------------------------------------------
quickStart :: Page
quickStart = Page
  { slug = "quick-start"
  , group = start
  , title = "Quick start"
  , blurb = "Install the miso CLI, make a project from the lynx template, build it, and run it on a device."
  , body =
    [ Lead [ "From nothing to a counter on a phone in five steps." ]
    , Steps
      [ ( "Install miso"
        , [ Para
            [ "The script downloads the release for your machine, checks its sha256, shows what it will put in "
            , c "~/.miso", " and asks before it does." ]
          , sh "curl -fsSL https://haskell-miso.org/download | sh"
          , Para
            [ "A LynxJS build also needs a C compiler, ", a "https://emscripten.org" "emscripten", " and "
            , a "https://nodejs.org" "Node.js", ". ", c "miso doctor", " checks for all three and says where to get \
              \what is missing." ]
          , sh "miso doctor"
          ] )
      , ( "Make a project"
        , [ sh "miso new my-app --template lynx\ncd my-app"
          , Para
            [ "The template is a counter, with the iOS, Android and HarmonyOS apps that run it. "
            , doc "project" "Project layout", " says what each file is for." ]
          ] )
      , ( "Build it"
        , [ sh "miso build      # dist/main.lynx.bundle"
          , Para
            [ "The first build installs LynxJS's bundler with ", c "npm install", ", so it takes longer than the ones \
              \after it. The bundle is copied into ", c "ios/", ", ", c "android/", " and ", c "harmony/", "." ]
          ] )
      , ( "Run it"
        , [ Para [ "Each app is an ordinary project for its platform. Build and launch one the usual way:" ]
          , runTabs
          , Para [ doc "run" "Run on a device", " lists what each platform needs installed." ]
          ] )
      , ( "Change it"
        , [ Para
            [ "Edit ", c "app/Main.hs", ", run ", c "miso build", " again, and launch the app again. While you work, "
            , c "miso watch", " type checks on every save and shows the first error, in under a second." ]
          , sh "miso watch"
          ] )
      ]
    ]
  }
-----------------------------------------------------------------------------
-- | How to build and launch each of the template's apps.
runTabs :: Block
runTabs =
  Tabs "platform"
  [ ( "Android"
    , [ sh "cd android\n./gradlew installDebug"
      , Para [ "With a device or an emulator attached." ] ] )
  , ( "iOS"
    , [ sh "cd ios\nxcodegen generate\npod install\nopen MisoLynx.xcworkspace"
      , Para [ "Then run it from Xcode, on a simulator or a device." ] ] )
  , ( "HarmonyOS"
    , [ sh "cd harmony\nohpm install --all\nhvigorw assembleHap --mode module -p product=default -p buildMode=debug --no-daemon" ] )
  ]
-----------------------------------------------------------------------------
firstComponent :: Samples -> Page
firstComponent s = Page
  { slug = "first-component"
  , group = start
  , title = "Your first component"
  , blurb = "The counter of the lynx template, read a piece at a time: actions, update, view, and the entry point."
  , body =
    [ Lead
      [ "The template's ", c "app/Main.hs", " is a counter: a number, a button that adds one and a button that \
        \takes one away. It is about sixty lines, and every native miso app has the same four parts." ]
    , H2 "Actions"
    , Para
      [ "An action is something that can happen. Here there are two. They need JSON instances because an action \
        \may have to travel from one thread to the other, and it travels as JSON." ]
    , Code Haskell "app/Main.hs" (s "action.hs")
    , Note
      [ "MicroHs does not derive these instances, so they are written out. For a type with a few \
        \constructors it is a few lines. ", doc "microhs" "Writing for MicroHs", " has more on this." ]
    , H2 "Model and update"
    , Para
      [ "The model is an ", c "Int", ". ", c "update_", " says what each action does to it, and may also start \
        \effects: here it writes the new count to the device's log. It runs on the ", bts, "." ]
    , Para
      [ c "+=", " and ", c "-=", " come from ", c "Miso.Lens", ". They change the part of the model a lens points \
        \at, and ", c "this", " is the lens for the whole model." ]
    , Code Haskell "app/Main.hs" (s "update.hs")
    , H2 "View"
    , Para
      [ "The view draws the model. ", c "view_", " is LynxJS's container and ", c "text_", " its text, in place of "
      , c "div_", " and ", c "span_", ". Styles are inline, with ", c "Miso.CSS", ". ", c "onTap"
      , " names the action a press sends." ]
    , Code Haskell "app/Main.hs" (s "view.hs")
    , Para
      [ "LynxJS has no built-in button element, so ", c "button", " here is a plain function that returns a styled "
      , c "view_", ". Small helpers like it are how you build up a vocabulary of your own." ]
    , H2 "Entry point"
    , Para
      [ c "native", " starts the app on LynxJS, as ", c "startApp", " does in a browser. ", c "nativeEvents"
      , " is the list of LynxJS events miso listens for, as ", c "defaultEvents", " is for the DOM." ]
    , Code Haskell "app/Main.hs" (s "main.hs")
    , Para
      [ "The root component is handed over as ", c "static (mountStatic app)", " and not just ", c "app"
      , ", because both threads have to be able to find it. ", doc "static-mounting" "Static mounting"
      , " explains why." ]
    , H2 "The whole file"
    , Code Haskell "app/Main.hs" (s "counter.hs")
    ]
  }
-----------------------------------------------------------------------------
project :: Samples -> Page
project s = Page
  { slug = "project"
  , group = start
  , title = "Project layout"
  , blurb = "What miso new --template lynx makes: miso.yml, the app, the bundler's two files, and three platform apps."
  , body =
    [ Lead [ c "miso new my-app --template lynx", " makes a project that builds and runs as it is." ]
    , Code Plain "" (s "tree.txt")
    , H2 "miso.yml"
    , Para
      [ "The project file, in place of a .cabal file. ", c "target: lynx", " is what makes ", c "miso build"
      , " produce a LynxJS bundle instead of a page for the browser." ]
    , Code Yaml "miso.yml" (s "miso.yml")
    , Para
      [ "The ", c "flags", " line builds miso for LynxJS: ", c "native", " turns on ", c "Miso.Native"
      , " and the modules under it, and the flags with a minus in front turn off parts that a MicroHs build for a \
        \device does not use. Leave the line as the template has it." ]
    , Para
      [ "Other packages go in ", c "dependencies", " as on any miso project: ", c "miso add split"
      , " adds one from Hackage, at the version of a Stackage snapshot. ", a cliSite "The miso CLI's site"
      , " describes every field." ]
    , H2 "package.json and lynx.config.mjs"
    , Para
      [ "These two belong to ", a "https://lynxjs.org/rspeedy" "Rspeedy", ", LynxJS's bundler. ", c "package.json"
      , " pins it, at the versions miso's own LynxJS builds use, and ", c "lynx.config.mjs"
      , " points it at the JavaScript that MicroHs wrote. You should not need to edit either." ]
    , Para
      [ "Your app has no React in it, but ", c "@lynx-js/react", " is still needed: ", c "pluginReactLynx"
      , " is what makes a two-thread bundle, and it will not start without that package. None of it ends up \
        \in your bundle. All three are build tools, which is why they are ", c "devDependencies", "." ]
    , Code Json "package.json" (s "package.json")
    , Code Js "lynx.config.mjs" (s "lynx.config.mjs")
    , H2 "android/, ios/ and harmony/"
    , Para
      [ "Three small apps, one for each platform, whose only job is to load ", c "main.lynx.bundle"
      , " and show it. ", c "miso build", " copies the bundle into each one that is there, so delete the ones you \
        \do not ship. They come from miso's own ", a (misoRepo <> "/tree/master/sample-app-native") "sample-app-native"
      , " hosts, and each has a README of its own." ]
    , H2 "What builds leave behind"
    , Table [ "", "" ]
      [ [ [ c ".miso/" ], [ "Installed packages, and ", c ".miso/lynx/index.js", ": your program as JavaScript." ] ]
      , [ [ c "dist/" ], [ c "main.lynx.bundle", ", the file the apps load." ] ]
      , [ [ c "node_modules/" ], [ "LynxJS's bundler." ] ]
      , [ [ c ".miso-build.log" ], [ "The whole log of the last build." ] ]
      ]
    , Para [ "All four are in the template's ", c ".gitignore", ", and ", c "miso clean", " removes the first two." ]
    ]
  }
-----------------------------------------------------------------------------
building :: Page
building = Page
  { slug = "build"
  , group = start
  , title = "Build a bundle"
  , blurb = "What miso build does for a lynx program, what it needs, and the other commands you will use while you work."
  , body =
    [ Lead
      [ "A LynxJS app is one file, ", c "main.lynx.bundle", ". ", c "miso build", " makes it from your Haskell in \
        \three stages, and you run one command for all of them." ]
    , H2 "From source to bundle"
    , Steps
      [ ( "MicroHs compiles"
        , [ Para
            [ "The compiler built into the miso tool compiles ", c "app/Main.hs", ", and emscripten turns the \
              \result into JavaScript: ", c ".miso/lynx/index.js", "." ] ] )
      , ( "Rspeedy bundles"
        , [ Para
            [ "LynxJS's bundler packs that JavaScript into ", c "dist/main.lynx.bundle", ". It compiles it twice, \
              \once for each thread, which is how the same program ends up running on both." ] ] )
      , ( "miso copies"
        , [ Para
            [ "The bundle goes into the apps that are in the project: ", c "android/", ", ", c "ios/", " and "
            , c "harmony/", ". Android and HarmonyOS also get its sha256, in ", c "main.lynx.bundle.sha256"
            , ", which those apps check when they are built." ] ] )
      ]
    , H2 "What it needs"
    , List
      [ [ "A C compiler. MicroHs compiles by way of C." ]
      , [ a "https://emscripten.org" "emscripten", " (", c "emcc", "), which makes the JavaScript." ]
      , [ a "https://nodejs.org" "Node.js", " (", c "node", " and ", c "npm", "), which runs the bundler." ]
      ]
    , Para
      [ c "miso build", " checks for ", c "emcc", ", ", c "node", " and ", c "npm"
      , " before it installs anything, and says where to get them. ", c "miso doctor"
      , " checks everything, in a project and outside one." ]
    , H2 "While you work"
    , Table [ "Command", "What it does" ]
      [ [ [ c "miso build" ], [ "Builds the bundle and copies it into the apps." ] ]
      , [ [ c "miso watch" ], [ "Type checks on every save, without generating code, and shows the first error with its file, line and column." ] ]
      , [ [ c "miso repl" ], [ "MicroHs, interactively, with the project's modules and packages." ] ]
      , [ [ c "miso add PKG" ], [ "Adds a package from Hackage to ", c "miso.yml", " and installs it." ] ]
      , [ [ c "miso lock" ], [ "Writes ", c "miso.lock", ", which pins every package. Commit it." ] ]
      , [ [ c "miso doctor" ], [ "Checks the tools, and says how to fix what is missing." ] ]
      , [ [ c "miso clean" ], [ "Removes ", c "dist/", ", ", c ".miso/", " and the caches." ] ]
      ]
    , Note
      [ c "miso dev", ", which rebuilds and reloads a page on save, is for browser programs. For a LynxJS program the \
        \loop is ", c "miso watch", " for errors as you type, then ", c "miso build", " and a relaunch to see the \
        \change." ]
    , H2 "When a build fails"
    , Para
      [ "On a terminal the build shows its progress, then what the compiler said: warnings, or the error. MicroHs \
        \stops at the first error, so the next one shows once that one is fixed. The whole log is in "
      , c ".miso-build.log", ". ", a "https://github.com/haskell-miso/cli/blob/main/docs/manual.md" "The miso manual"
      , " describes every command in full." ]
    ]
  }
-----------------------------------------------------------------------------
running :: Page
running = Page
  { slug = "run"
  , group = start
  , title = "Run on a device"
  , blurb = "Build and launch the Android, iOS and HarmonyOS apps of a project, and read their logs."
  , body =
    [ Lead
      [ "After ", c "miso build", ", each of the project's apps has the bundle inside it. Building and launching \
        \one is the same as for any app on that platform." ]
    , H2 "Build and launch"
    , runTabs
    , H2 "What each platform needs"
    , Table [ "Platform", "Install" ]
      [ [ [ "Android" ], [ "JDK 17 and the Android SDK, or Android Studio." ] ]
      , [ [ "iOS" ], [ "macOS with Xcode, and ", c "brew install xcodegen cocoapods", "." ] ]
      , [ [ "HarmonyOS" ], [ a "https://developer.huawei.com/consumer/en/download/command-line-tools-for-hmos" "The command-line tools"
          , " of ", a "https://developer.huawei.com/consumer/en/deveco-studio/" "DevEco Studio", "." ] ]
      ]
    , H2 "After a change"
    , Para
      [ "Run ", c "miso build", " again, then build and launch the app again. The Android and HarmonyOS apps \
        \compare the bundle with its sha256 when they build, and refuse a pair that does not match, so let "
      , c "miso build", " copy both files and do not copy the bundle by hand." ]
    , H2 "Logs"
    , Para
      [ c "consoleLog", " writes to the device's log. The template's counter logs its count on every press, which \
        \is a quick way to check that ", c "update", " ran." ]
    , Table [ "Platform", "Where to look" ]
      [ [ [ "Android" ], [ c "adb logcat" ] ]
      , [ [ "iOS" ], [ "Console.app, or Xcode's console" ] ]
      ]
    , H2 "Lynx Explorer"
    , Para
      [ "The bundle is an ordinary LynxJS bundle, so ", a "https://lynxjs.org/guide/start/quick-start" "Lynx Explorer"
      , ", LynxJS's own app for trying bundles, can load it too. Serve ", c "dist/"
      , " with any static file server and open the bundle's URL in the app, using your machine's address on the \
        \network." ]
    , sh "python3 -m http.server 8080 -d dist\n# then open http://YOUR-IP:8080/main.lynx.bundle in Lynx Explorer"
    ]
  }
-----------------------------------------------------------------------------
microhs :: Samples -> Page
microhs s = Page
  { slug = "microhs"
  , group = start
  , title = "Writing for MicroHs"
  , blurb = "What MicroHs is, why the miso CLI is built on it, and the few places where code for it differs from code for GHC."
  , body =
    [ Lead
      [ a "https://github.com/augustss/MicroHs" "MicroHs", " is a small Haskell compiler by Lennart Augustsson. The \
        \miso tool has it built in, with miso and its dependencies already compiled, which is why installing one \
        \binary is the whole setup." ]
    , Para
      [ "It compiles the Haskell that miso apps are written in, including the extensions these docs use: "
      , c "LambdaCase", ", ", c "OverloadedStrings", " and ", c "StaticPointers"
      , ". A few things that GHC programs lean on are not there, and they change how some code is written." ]
    , H2 "JSON instances are written by hand"
    , Para
      [ "Actions and models cross between the threads as JSON, so they need ", c "ToJSON", " and ", c "FromJSON"
      , " instances. MicroHs has no ", c "Generic", " metadata to derive them from, so you write them:" ]
    , Code Haskell "" (s "action.hs")
    , Para
      [ "Here each action is a string. A constructor with fields would be an object, with ", c "object", " and "
      , c "withObject", ". Keep the two instances side by side so that a new constructor is hard to add to one \
        \and forget in the other." ]
    , H2 "No Template Haskell"
    , Para
      [ "The template turns miso's ", c "template-haskell", " flag off. Lenses are written with ", c "lens"
      , " from ", c "Miso.Lens", " and not generated, and anything else you would splice is written out." ]
    , H2 "Packages"
    , Para
      [ "Dependencies come from Hackage, at the versions of a Stackage snapshot, or from git or a local path. Not \
        \every package on Hackage builds with MicroHs. ", c "miso add", " builds a package as it adds it, and puts "
      , c "miso.yml", " back as it was if the build fails, so trying one costs nothing." ]
    , H2 "Errors, one at a time"
    , Para
      [ "MicroHs reports the first error and stops. ", c "miso watch"
      , " is built around that: it type checks on every save and shows that one error with its file, line and \
        \column, or ", c "All good", "." ]
    , H2 "The same code on GHC"
    , Para
      [ "Code written this way also compiles with GHC, so nothing here locks a project to one compiler. These docs \
        \only describe the MicroHs build. For GHC's JavaScript backend, see the native section of "
      , a "https://haskell-miso.org/docs/native/overview/" "haskell-miso.org", "." ]
    ]
  }
-----------------------------------------------------------------------------
dualThread :: Page
dualThread = Page
  { slug = "dual-thread"
  , group = concepts
  , title = "The two threads"
  , blurb = "LynxJS runs an app on a background thread and a main thread. What each one does in miso, and what crosses between them."
  , body =
    [ Lead
      [ "A LynxJS app runs in two JavaScript engines at once. One has the screen. The other has everything else. \
        \The same compiled Haskell program is loaded into both, and miso gives each copy a different job." ]
    , Api
      [ ( "BTS", Bts
        , [ "Where your app thinks. ", c "update", " runs here, and so do effects, subscriptions and all of the \
            \virtual DOM diffing. Unless you say otherwise, every handler you write runs here. LynxJS calls its \
            \code the background thread script." ] )
      , ( "MTS", Mts
        , [ "Where pixels land. It owns the tree of native elements and applies changes to it. It can also run \
            \a handler of yours directly, for the few interactions that cannot wait for a round trip. LynxJS calls \
            \its code the main thread script." ] )
      ]
    , Para
      [ "The rule to remember: ", b "everything starts on the background thread", ". The main thread is a surface \
        \that the background thread draws on, from across the gap." ]
    , H2 "One tap, start to finish"
    , Para [ "Here is what happens when someone presses the counter's plus button." ]
    , Steps
      [ ( "The main thread sees the tap", [ Para [ "Touches arrive where the screen is. miso's event delegation finds the handler: ", c "onTap AddOne", "." ] ] )
      , ( "The action crosses over", [ Para [ "The handler belongs to the background thread, so the main thread sends the action there, as JSON." ] ] )
      , ( "update runs", [ Para [ "On the background thread, the model goes from 0 to 1. miso draws the view again and diffs it against the last one." ] ] )
      , ( "The patch crosses back", [ Para [ "The diff is one change: set a text node to 1. It is sent to the main thread." ] ] )
      , ( "The main thread paints", [ Para [ "It applies the change to the native text view." ] ] )
      ]
    , Para
      [ "The demo on ", a "../../" "the front page", " plays these five steps, slowed down. On a device they take \
        \a few milliseconds, which is fine for a press. It is too slow for a view that has to track a finger, \
        \and ", doc "main-thread-events" "main-thread events", " are for that." ]
    , H2 "What crosses, and how"
    , Table [ "What", "Direction", "How" ]
      [ [ [ "Actions from events" ], [ "main to background" ], [ "As JSON, hence the ", c "ToJSON", " and ", c "FromJSON", " instances." ] ]
      , [ [ "Patches" ], [ "background to main" ], [ "The result of each diff: create, set, append, remove." ] ]
      , [ [ "The model" ], [ "background to main" ], [ "A copy, as JSON, each time it changes. Main-thread handlers can read it." ] ]
      , [ [ "Components" ], [ "both" ], [ "By name and not by value: a ", doc "static-mounting" "static pointer", "." ] ]
      ]
    , Para
      [ "Closures do not cross. A function that has captured local variables cannot be turned into JSON, so \
        \whatever goes over the gap is either plain data or the name of something both sides already have. \
        \Most of the rules in the pages that follow come from this one fact." ]
    , Note
      [ "Props and the app's context are not copied to the main thread after the first frame. They stay on the \
        \background thread, as React state does in ReactLynx. If a main-thread handler needs one of them, put it in \
        \the model." ]
    , H2 "The first frame"
    , Para
      [ "The first draw is the exception to the rule above. If the main thread waited for the background thread to \
        \boot, diff and send patches, the app would open on a blank screen. So the main thread draws the first \
        \frame itself: it has the same program and the same root component, so it can build the same tree." ]
    , Para
      [ "The background thread builds that tree too, and numbers its nodes the same way, so both sides agree on \
        \which element is which. It does not send patches for it, since those elements are already on screen. \
        \From then on the jobs are fixed: the background thread diffs, and the main thread applies. LynxJS calls \
        \this the instant first frame." ]
    , H2 "Knowing where you are"
    , Para
      [ "Three ", c "Bool", "s, exported from ", c "Miso", ", say which copy of the program is running. Exactly one \
        \is ", c "True", ", and it does not change while the program runs." ]
    , Api
      [ ( "bts", Bts, [ "This is the background thread." ] )
      , ( "mts", Mts, [ "This is the main thread." ] )
      , ( "web", Both, [ "This is a browser build, and neither LynxJS thread." ] )
      ]
    , Para
      [ "You will mostly use them to pin a subscription to one thread: see "
      , doc "effects-and-threads" "Effects and subscriptions", "." ]
    ]
  }
-----------------------------------------------------------------------------
staticMounting :: Samples -> Page
staticMounting s = Page
  { slug = "static-mounting"
  , group = concepts
  , title = "Static mounting"
  , blurb = "Components cross between the threads by name, as static pointers: mountStatic, vcomp and their one restriction."
  , body =
    [ Lead
      [ "Both threads have to mount the same components, but a component is a record of functions, and functions \
        \cannot be sent as JSON. miso sends a name for it and lets the other side look it up. That name is a \
        \static pointer, and it needs the ", c "StaticPointers", " extension." ]
    , H2 "The root"
    , Para [ "Wrap the root component in ", c "mountStatic", ", and that in ", c "static", ":" ]
    , Code Haskell "" (s "main.hs")
    , Para
      [ c "static", " gives the expression a key that is the same in both copies of the program. The main thread \
        \uses the key to find the root and draw the first frame, without being sent anything." ]
    , H2 "Children"
    , Para [ "A child component is put in a view the same way, with ", c "vcomp_", ":" ]
    , Code Haskell "" (s "child.hs")
    , Para
      [ "Use ", c "vcomp", " for a child that takes props, and ", c "vcomp_", " for one that takes none. The key \
        \is the mount's identity, so no ", c "Key", " of your own is needed. For a child that reads the context, \
        \mount ", c "child { useContext = True }", "." ]
    , Warn
      [ b "Static means top-level. ", "A ", c "static", " expression can only mention top-level definitions. It \
        \cannot capture a local variable, a function argument, or anything from a ", c "where"
      , ". So components and main-thread handlers are top-level definitions, and the data they need at run time \
        \comes to them as props or in the event." ]
    , H2 "Why not (+>)"
    , Para
      [ "The web's ways of mounting, ", c "(+>)", ", ", c "mount_", " and ", c "mountWithProps_"
      , ", still compile on LynxJS, but they make a component with no static key. That is fine for a component that \
        \is part of the first frame. For one that appears later, in a list or behind a condition, the main thread \
        \never learns of it, and main-thread handlers inside it do nothing, without an error." ]
    , Para [ "Use ", c "vcomp", " with ", c "mountStatic", " for every child and the question does not come up." ]
    ]
  }
-----------------------------------------------------------------------------
events :: Samples -> Page
events s = Page
  { slug = "main-thread-events"
  , group = concepts
  , title = "Main-thread events"
  , blurb = "Each handler chooses its thread. The Main variants run on the main thread, in the same frame, for gestures and scrolling."
  , body =
    [ Lead
      [ "Which thread handles an event is decided handler by handler, and not by the kind of event. The same tap \
        \can be handled on the ", bts, " for one element and on the ", mts, " for the one next to it." ]
    , H2 "The default"
    , Para
      [ "A plain handler such as ", c "onTap", " runs on the background thread. The event is sent over, "
      , c "update", " runs, the view is diffed, and a patch comes back. Nothing runs on the main thread unless \
        \you ask for it." ]
    , Code Haskell "" (s "tap-bts.hs")
    , Para
      [ "This is the right choice nearly always: it is where the model is, and the round trip is short. It is the \
        \wrong choice when the screen has to move with a finger, because the view is then always one round trip \
        \behind." ]
    , H2 "Asking for the main thread"
    , Para
      [ "Handlers have variants that end in ", c "Main", ": ", c "onTapMain", ", ", c "onTouchMoveMain"
      , " and so on. These run on the main thread, at once, with no diff, no patch and no round trip." ]
    , Code Haskell "" (s "tap-mts.hs")
    , Para
      [ "The handler has to be found on the main thread, so it is wrapped in ", c "static", " and put in the view \
        \with ", c "event", ". The rule of ", doc "static-mounting" "static mounting"
      , " applies: it can only mention top-level definitions." ]
    , Para
      [ "A main-thread handler does not change the model. It changes the element directly, with the functions of "
      , c "Miso.Native.MainThread", " such as ", c "setStyleProperty", ". The variants that end in ", c "MainWith"
      , " are also given the element that was touched, as a ", c "DOMRef", "." ]
    , H2 "on and onMain"
    , Para
      [ "The named handlers are built from two general ones, which take the same three arguments: the event's \
        \name, a decoder for it, and a function to an action." ]
    , Code Haskell "" (s "on-generic.hs")
    , Api
      [ ( "on", Bts, [ "An ordinary attribute. It is used only where it is written, so it may capture anything in scope." ] )
      , ( "onMain", Mts, [ "An event handler that the main thread looks up by key, so it goes in with ", c "event . static", "." ] )
      ]
    , Para [ c "onMainWithOptions", " takes the phase and options too, as ", c "onWithOptions", " does." ]
    , H2 "Reading the model"
    , Para
      [ "A static handler cannot capture the model from the view around it. The main thread keeps its own copy, \
        \which the background thread updates whenever the model changes, and hands it to the handlers that ask. \
        \That copy can be slightly behind, so treat it as recent and not as current." ]
    , Para
      [ "To change the model from a main-thread handler, send an action to the background thread with ", c "runOnBG"
      , ": see ", doc "effects-and-threads" "Effects and subscriptions", "." ]
    , Warn
      [ b "One owner for each property. ", "Both threads write to the same elements, and nothing referees. If a \
        \main-thread handler sets an element's ", c "transform", ", the view must not set that element's "
      , c "transform", " as well, or each will overwrite the other. Give the main thread the properties that \
        \animate, usually ", c "transform", " and ", c "opacity", ", and leave them out of the view." ]
    ]
  }
-----------------------------------------------------------------------------
effects :: Samples -> Page
effects s = Page
  { slug = "effects-and-threads"
  , group = concepts
  , title = "Effects and subscriptions"
  , blurb = "runOnBG and runOnMain send an action to the other thread. Subscriptions start on both threads unless you pin them to one."
  , body =
    [ Lead
      [ "An ", c "IO", " action cannot be sent to the other thread, but an action of your ", c "Action"
      , " type can: it is data. So work for the other thread is written as an action, and sent there." ]
    , Api
      [ ( "runOnBG action", Bts
        , [ "Run this action's ", c "update", " on the background thread. A main-thread handler uses it to change \
            \the model, which only the background thread may do." ] )
      , ( "runOnMain action", Mts
        , [ "Run this action's ", c "update", " on the main thread. An effect on the background thread uses it \
            \to do something to an element directly." ] )
      ]
    , Para
      [ "Each sends only that action, and its ", c "update", " runs once, on the thread named. If you are already \
        \on that thread, it is an ordinary dispatch. In a browser build both are the same as ", c "issue"
      , ", so shared code needs no special case." ]
    , H2 "Subscriptions run twice"
    , Para
      [ "A component's subscriptions start on every thread the component is mounted on, which is both. Each copy \
        \feeds the scheduler of its own thread. For a subscription that holds something, that is one too many: \
        \two sockets, or a timer that fires on both sides." ]
    , Para [ "Pin it to one thread with ", c "bts", " or ", c "mts", ":" ]
    , Code Haskell "" (s "subs.hs")
    , Para [ "On the other thread, ", c "when", " does nothing and the subscription ends at once." ]
    , Warn
      [ b "Guard anything that should exist once. ", "A connection, a timer, a listener on a native module: if \
        \there must be one of it, it needs a ", c "bts", " or ", c "mts", " guard." ]
    ]
  }
-----------------------------------------------------------------------------
mainThreadState :: Samples -> Page
mainThreadState s = Page
  { slug = "main-thread-state"
  , group = concepts
  , title = "State on the main thread"
  , blurb = "MainThreadRef holds values that only the main thread needs, and eachFrame runs a loop in step with the display."
  , body =
    [ Lead
      [ "A gesture needs somewhere to keep what it knows between events: how far the finger has moved, how fast, \
        \whether a drag is under way. That does not belong in the model, which lives on the other thread. It \
        \belongs in a ", c "MainThreadRef", "." ]
    , H2 "MainThreadRef"
    , Code Haskell "" (s "ref.hs")
    , Para
      [ "It is a mutable cell that lives on the ", mts, ", and corresponds to ReactLynx's ", c "MainThreadRef"
      , ". Read it with ", c "readMainThreadRef", ", write it with ", c "writeMainThreadRef", ", and change it with "
      , c "modifyMainThreadRef", ". ", c "modifyMainThreadRef_", " takes a ", c "State"
      , " action, so the operators of ", c "Miso.Lens", " work on it." ]
    , Note
      [ "Define each ref at the top level, with a ", c "NOINLINE", " pragma of its own as above. The pragma keeps \
        \it one cell, shared by everything that uses it." ]
    , H2 "eachFrame"
    , Para
      [ c "eachFrame", " calls a function once for each frame the display draws, with the frame's time, for as \
        \long as the function returns ", c "True", ". Together with a ref it makes an animation loop: touch \
        \handlers write the latest position into the ref, and the loop reads it and moves the element, at most \
        \once a frame." ]
    , Code Haskell "" (s "follow.hs")
    , Para
      [ "Several touch events can arrive within one frame. Painting from the loop and not from the handlers means \
        \the element is moved once, to the newest position." ]
    , H2 "Telling the model"
    , Para
      [ "While a drag is under way, the main thread has all it needs. When it ends, the rest of the app usually \
        \needs to know where the element stopped. Send that with ", c "runOnBG"
      , ", as one action, and let ", c "update", " put it in the model." ]
    ]
  }
-----------------------------------------------------------------------------
platformApis :: Samples -> Page
platformApis s = Page
  { slug = "platform-apis"
  , group = concepts
  , title = "Which API on which thread"
  , blurb = "Native modules exist only on the background thread, and element operations only on the main thread. A table of both."
  , body =
    [ Lead
      [ "Not every API exists on both threads. Calling one from the wrong thread is not a type error: it fails, \
        \or does nothing, when the app runs. This page is the list." ]
    , Table [ "API", "Background thread", "Main thread" ]
      [ [ [ c "update", ", effects, default handlers" ], [ "yes" ], [ "with ", c "runOnMain" ] ]
      , [ [ c "Miso.Native.Module" ], [ "yes" ], [ "no: undefined" ] ]
      , [ [ c "Miso.Native.MainThread" ], [ "no: does nothing" ], [ "yes" ] ]
      , [ [ c "MainThreadRef" ], [ "not used" ], [ "yes" ] ]
      , [ [ "Subscriptions" ], [ "yes, guard with ", c "bts" ], [ "yes, guard with ", c "mts" ] ]
      ]
    , Para [ "Neither module is exported from ", c "Miso.Native", ". Import the one you need." ]
    , H2 "Native modules"
    , Para
      [ c "Miso.Native.Module", " calls LynxJS's ", a "https://lynxjs.org/guide/use-native-modules.html" "native modules"
      , ": the platform's own code, for storage, the clipboard, device information, and whatever you add in Swift, \
        \Objective-C, Kotlin or Java. They exist only on the ", bts, "." ]
    , Code Haskell "" (s "module.hs")
    , Api
      [ ( "callNativeModule", Bts, [ "Calls a method that returns nothing." ] )
      , ( "callNativeModuleWith", Bts, [ "Calls a method that answers through a callback, and decodes the answer with ", c "FromJSON", "." ] )
      ]
    , Para
      [ c "update", " runs on the background thread, so calling a module from an effect works as it is. From a \
        \main-thread handler, go to the background thread first with ", c "runOnBG"
      , ". On the main thread the modules are undefined, and a call writes an error to the log." ]
    , H2 "Element operations"
    , Para
      [ c "Miso.Native.MainThread", " changes elements directly: ", c "setStyleProperty", ", "
      , c "setStylePropertyTransform", ", ", c "eachFrame", ". These exist only on the ", mts
      , ". Call them from a ", c "Main", " handler, or from ", c "update", " by way of ", c "runOnMain"
      , ". On the background thread they do nothing." ]
    , H2 "Code that runs on both"
    , Para
      [ "A subscription, or a helper that both kinds of handler share, may run on either thread. Guard the parts \
        \that belong to one with ", c "when bts", " or ", c "when mts", ", as in "
      , doc "effects-and-threads" "Effects and subscriptions", "." ]
    ]
  }
-----------------------------------------------------------------------------
