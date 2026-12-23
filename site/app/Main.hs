{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- | miso for Lynx's website: this program (a native MicroHs program: miso
-- run) renders the landing page and the docs with miso's views to public/.
-- build.sh makes the whole site: public/, with static/.
-----------------------------------------------------------------------------
module Main where
-----------------------------------------------------------------------------
import qualified Data.ByteString.Lazy as L
import           System.Directory (createDirectoryIfMissing)
-----------------------------------------------------------------------------
import           Miso.Html.Render (toHtml)
-----------------------------------------------------------------------------
import           Site.Docs (Page (..), docPage)
import           Site.Home (home)
import           Site.Pages (pages)
-----------------------------------------------------------------------------
-- | The code samples the pages show (samples/).
sampleNames :: [String]
sampleNames =
  [ "counter.hs", "action.hs", "update.hs", "view.hs", "main.hs", "child.hs"
  , "tap-bts.hs", "tap-mts.hs", "on-generic.hs", "subs.hs", "ref.hs", "follow.hs", "module.hs"
  , "miso.yml", "package.json", "lynx.config.mjs", "tree.txt"
  ]
-----------------------------------------------------------------------------
main :: IO ()
main = do
  texts <- mapM (\n -> readFile ("samples/" ++ n)) sampleNames
  let samples n = case lookup n (zip sampleNames texts) of
        Just t -> t
        Nothing -> error ("no sample " ++ n ++ " in sampleNames")
      docs = pages samples
  L.writeFile "public/index.html" (toHtml (home samples docs))
  mapM_ (write docs) docs
  where
    write docs page = do
      let dir = if slug page == "" then "public/docs" else "public/docs/" ++ slug page
      createDirectoryIfMissing True dir
      L.writeFile (dir ++ "/index.html") (toHtml (docPage docs page))
-----------------------------------------------------------------------------
