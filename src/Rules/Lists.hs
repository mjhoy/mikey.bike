{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Rules.Lists (rules, renderStars) where

import AssetHashing (FileHashes, rewriteAssetUrls)
import Contexts.Layout (Layout (..), layoutCtx)
import Hakyll
import Text.Read (readMaybe)

starCtx :: Compiler (Context String)
starCtx = do
  ident <- getUnderlying
  stars <- getMetadataField ident "stars"
  case renderStars stars of
    Right rendered -> pure (constField "stars" rendered)
    Left err -> fail (toFilePath ident ++ ": " ++ err)

renderStars :: Maybe String -> Either String String
renderStars Nothing = Right ""
renderStars (Just s) = case readMaybe s :: Maybe Int of
  Just 0 -> Right ""
  Just 1 -> Right "★"
  Just 2 -> Right "★★"
  Just 3 -> Right "★★★"
  _ -> Left ("got " ++ s ++ " for stars; can only be 0, 1, 2 or 3")

listCtx :: Context String
listCtx = dateField "date" "%B %e, %Y" <> defaultContext

loadItems :: Compiler [Item String]
loadItems = loadAllSnapshots "lists/**" "content"

rules :: FileHashes -> Rules ()
rules assetHashes = do
  match "lists/**" $ do
    compile $ do
      stars <- starCtx
      pandocCompiler
        >>= loadAndApplyTemplate "templates/lists/item.html" (stars <> listCtx)
        >>= rewriteAssetUrls assetHashes
        >>= saveSnapshot "content"

  create ["lists.html"] $ do
    route idRoute
    compile $ do
      items <- recentFirst =<< loadItems
      let ctx = listField "items" listCtx (pure items)
      makeItem ("" :: String)
        >>= loadAndApplyTemplate "templates/lists/home.html" ctx
        >>= loadAndApplyTemplate "templates/base/layout.html" (layoutCtx $ Layout{title = Just "Lists", rssFeed = Nothing})
        >>= rewriteAssetUrls assetHashes
