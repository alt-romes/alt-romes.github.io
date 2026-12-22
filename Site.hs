--------------------------------------------------------------------------------
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

import GHC.Generics
import Control.Monad.Except
import Control.Monad.IO.Class
import Data.Either
import Data.Time
import Data.Yaml as Y
import Data.String
import Data.List (intersperse)
import Data.Map (Map, singleton)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Set as Set

import Text.Blaze.Html5.Attributes (href, class_, style)
import Text.Blaze.Html.Renderer.String (renderHtml)
import Text.Blaze.Html5 (toHtml, (!), toValue)
import qualified Text.Blaze.Html5 as H

import Text.Pandoc.Highlighting (styleToCss)
import Text.Pandoc.Options      (ReaderOptions (..), WriterOptions (..), Extension(..), enableExtension, HighlightMethod (..))
import Skylighting (Style(..), ToColor(..), TokenType(..), TokenStyle(..), defStyle)

import Hakyll
import Hakyll.Images (loadImage, compressJpgCompiler)
import Data.Functor.Identity
import qualified Text.Pandoc.Templates as Pandoc
import Data.Maybe (mapMaybe, isJust, catMaybes, fromMaybe)

import System.FilePath.Posix
import Control.Applicative
import Text.Read

-- import Media

--------------------------------------------------------------------------------
main :: IO ()
main = hakyllWith config $ do

    -- Copy images
    match "images/**.jpeg" $ do
        route   idRoute
        compile $ loadImage >>= compressJpgCompiler 100

    match "images/**" $ do
        route   idRoute
        compile copyFileCompiler

    -- Copy papers
    match "data/papers/**" $ do
        route   idRoute
        compile copyFileCompiler

    -- Compress css stylesheets
    match "css/*.css" $ do
        route   idRoute
        compile compressCssCompiler

    -- Make clay stylesheets
    match "css/*.hs" $ do
        route   $ setExtension "css"
        compile $ getResourceString >>= withItemBody (unixFilter "cabal" ["exec", "--", "runghc", "-v0"])

    -- Create syntax stylesheet
    create ["css/syntax.css"] $ do
        route   idRoute
        compile $
            makeItem (styleToCss pandocCodeStyle)

    create ["CNAME"] $ do
        route   idRoute
        compile $ makeItem ("blog.romes.pt\n" :: String)

    -- Copy favicons to website root
    match "favicon/*" $ do
        route $ customRoute (takeFileName . toFilePath)
        compile copyFileCompiler

    -- Compile templates
    match "templates/*" $
        compile templateBodyCompiler

    tags <- buildTags "posts/**" (fromCapture "tags/*.html")

    let postCtx = postCtx' tags

    -- match "data/*" $ do
    --     route $ setExtension "html"
    --     compile $ dataCompiler
    --         >>= loadAndApplyTemplate "templates/data.html" defaultContext
    --         >>= relativizeUrls 

    -- match "assignments/*" $ do
    --     route $ setExtension "html"
    --     compile $ pandocCompilerS
    --         >>= loadAndApplyTemplate "templates/default.html" postCtx
    --         >>= relativizeUrls

    -- Archive (unlisted)
    match "archive/*.md" $ do
        route $ setExtension "html"
        compile $ pandocCompilerS
            >>= loadAndApplyTemplate "templates/default.html" postCtx
            >>= relativizeUrls

    -- create ["archive.html"] $ do
    --     route idRoute
    --     compile $ do
    --         posts <- recentFirst =<< loadAll "archive/*"
    --         let archiveCtx =
    --                 listField "posts" postCtx (return posts) <>
    --                 constField "title" "Archives"            <>
    --                 defaultContext

    --         makeItem ""
    --             >>= loadAndApplyTemplate "templates/archive.html" archiveCtx
    --             >>= loadAndApplyTemplate "templates/default.html" archiveCtx
    --             >>= relativizeUrls

    -- match "papers.md" $ do
    --     route $ setExtension "html"
    --     compile $ pandocCompilerS
    --         >>= loadAndApplyTemplate "templates/default.html" defaultContext
    --         >>= relativizeUrls

    -- TODO: match "projects/*" $ do

    -- Tags pages (posts by tag)
    tagsRules tags $ \tag pattern -> do
        route   idRoute
        compile $ do
          posts <- recentFirst =<< loadAll pattern
          let postsCtx =
                  constField "title" ("Posts tagged #" <> tag) <> 
                  listField "posts" postCtx (pure posts) <>
                  constField "tag" tag <>
                  defaultContext
          makeItem ""
           >>= loadAndApplyTemplate "templates/posts-tagged-x.html" postsCtx
           >>= loadAndApplyTemplate "templates/default.html" postsCtx
           >>= relativizeUrls

    -- Posts
    match "posts/**" $ do
        route $ setExtension "html"
        compile $ pandocCompilerS
            >>= saveSnapshot "content"
            >>= loadAndApplyTemplate "templates/post.html" postCtx
            >>= loadAndApplyTemplate "templates/default.html" postCtx
            >>= relativizeUrls

    -- WIP Posts
    match "wip-posts/**" $ do
        route $ setExtension "html"
        compile $ pandocCompilerS
            >>= loadAndApplyTemplate "templates/post.html" postCtx
            >>= loadAndApplyTemplate "templates/default.html" postCtx
            >>= relativizeUrls

    -- Publications page
    match "data/publications.yaml" $ do
        route $ constRoute "publications.html"
        compile $ do
            pubs <- readItemsList @Publication
            let pubsCtx =
                    listField "publications" pubCtx (pure pubs) <>
                    defaultContext
                pubCtx
                    =  field "title"      (pure . (.title) . itemBody)
                    <> field "authors"    (pure . (.authors) . itemBody)
                    <> field "abstract"   (pure . abstract . itemBody)
                    <> field "year"       (pure . show . (.year) . itemBody)
                    <> field "url"        (pure . (.url) . itemBody)
                    <> field "conference" (pure . (.conference) . itemBody)
                    <> field "notes"      (\item -> case (itemBody item).notes of
                                              Nothing -> empty
                                              Just n  -> pure n)
                    <> field "video"      (\item -> case (itemBody item).video of
                                              Nothing -> empty
                                              Just v  -> pure v)

            makeItem ""
                >>= loadAndApplyTemplate "templates/publications.html" pubsCtx
                >>= loadAndApplyTemplate "templates/default.html" pubsCtx
                >>= relativizeUrls

    -- Blog page (posts index)
    create ["posts.html"] $ do
        route idRoute
        compile $ do
            posts <- recentFirst =<< loadAll "posts/**"
            let postsCtx =
                    listField "posts" postCtx (pure posts) <>
                    -- listField "tags" (field "tag" (pure . itemBody)) (mapM (makeItem . fst) $ tagsMap tags) <>
                    tagCloudFieldWith "tag-cloud" renderTagCloudLink mconcat 80 125 tags <>
                    constField "title" "Romes' Post Library" <>
                    -- constField "description" "Musings" <>
                    defaultContext

            makeItem ""
                >>= loadAndApplyTemplate "templates/all-posts.html" postsCtx
                >>= loadAndApplyTemplate "templates/default.html" postsCtx
                >>= relativizeUrls

    -- Music page
    match "data/albums.yaml" $ do
      route $ constRoute "albums.html"
      compile $ do
        albums <- readItemsList @Album
        let albumsCtx =
                listField "albums" albumCtx (pure albums) <>
                constField "title" "Romes' Top Albums Library" <>
                constField "description" "Curated list of my top albums. Includes 8s and 9s too, not only perfect 10s." <>
                defaultContext
            albumCtx
              = field "title" (pure . (.title) . itemBody)
              <> field "year" (pure . show . (.year) . itemBody)
              <> field "artist" (pure . artist . itemBody)
              -- if conditionals check if key exists
              <> boolField "mark" (mark . itemBody)
              -- <> field "date" ...

        makeItem ""
            >>= loadAndApplyTemplate "templates/music.html" albumsCtx
            >>= loadAndApplyTemplate "templates/default.html" albumsCtx
            >>= relativizeUrls

    -- Main page
    match "index.html" $ do
        route idRoute
        compile $ do

            posts <- recentFirst =<< loadAll "posts/**"
            posts_metadata <- mapM (getMetadata . itemIdentifier) posts
            let posts_with_preview = catMaybes $ zipWith (\meta p -> (itemIdentifier p,) <$> lookupString "preview" meta) posts_metadata posts
                indexCtx = listField "posts" postCtx (pure $ take 8 posts)
                            <> headField "latest-preview" (map snd posts_with_preview)
                            <> headField "latest-preview-desc" (mapMaybe (lookupString "preview-desc") posts_metadata)
                            <> headField "latest-preview-url" (map ((-<.> "html") . toFilePath . fst) posts_with_preview)
                            <> tagsFieldWith (const $ pure $ map fst $ tagsMap tags) renderLink mconcat "tags" tags
                            -- <> tagCloudFieldWith "tag-cloud" renderTagCloudLink mconcat 80 125 tags -- for now, no tag cloud.
                            <> defaultContext

            getResourceBody
                >>= applyAsTemplate indexCtx
                >>= loadAndApplyTemplate "templates/default.html" indexCtx
                >>= relativizeUrls

    -- RSS Feed
    create ["rss.xml"] $ do
        route idRoute
        compile $ do
          let feedCtx = bodyField "description" <> postCtx
          posts <- recentFirst =<< loadAllSnapshots "posts/**" "content"
          -- All our posts have a description
          renderRss feedConfiguration feedCtx posts

    -- Atom Feed
    create ["atom.xml"] $ do
        route idRoute
        compile $ do
          let feedCtx = bodyField "description" <> postCtx
          posts <- recentFirst =<< loadAllSnapshots "posts/**" "content"
          -- All our posts have a description
          renderAtom feedConfiguration feedCtx posts

--------------------------------------------------------------------------------

postCtx' :: Tags -> Context String
postCtx' tags = dateField "date" "%b %e, %Y" <>
               tagsListField "tags" tags <>
               defaultContext

tagsListField :: String -> Tags -> Context a
tagsListField = tagsFieldWith getTags renderLink mconcat

renderLink :: String -> Maybe FilePath -> Maybe H.Html
renderLink tag Nothing      = Just $ do
  H.li ! class_ ("tag-" <> fromString tag) $ do
     "#"
     H.a ! href "/"
         $ toHtml tag
renderLink tag (Just url) = Just $ do
  H.li ! class_ ("tag-" <> fromString tag) $ do
     "#"
     H.a ! href ("/" <> toValue url)
         $ toHtml tag

-- | Styled pandoc compiler with emoji support and much more!
pandocCompilerS :: Compiler (Item String)
pandocCompilerS = do
    ident <- getUnderlying
    toc  <- getMetadataField ident "toc"
    let useToc = maybe True (== "true") toc
    pandocCompilerWith
        defaultHakyllReaderOptions
            { readerExtensions = enableExtension Ext_tex_math_dollars $
                                 enableExtension Ext_tex_math_double_backslash $
                                 enableExtension Ext_emoji $
                                 enableExtension Ext_inline_notes $
                                 enableExtension Ext_footnotes $
                                   readerExtensions defaultHakyllReaderOptions
            }
        defaultHakyllWriterOptions
            { writerHighlightMethod = Skylighting pandocCodeStyle
            , writerTableOfContents = useToc
            , writerNumberSections  = True
            , writerTOCDepth        = 2
            , writerTemplate        = if useToc then Just tocTemplate else Nothing
            }

-- | Rosé Pine Dawn
pandocCodeStyle :: Style
pandocCodeStyle = Style {..}
    where
        tokenStyles =
            CommentTok =: (color "#9893a5") { tokenItalic = True } <>
            KeywordTok =: (color "#286983") { tokenBold = True } <>
            ControlFlowTok =: (color "#286983") { tokenBold = True } <>
            DataTypeTok =: color "#56949f" <>
            FunctionTok =: color "#d7827e" <>
            StringTok =: color "#ea9d34" <>
            CharTok =: color "#ea9d34" <>
            DecValTok =: color "#ea9d34" <>
            BaseNTok =: color "#ea9d34" <>
            FloatTok =: color "#ea9d34" <>
            OperatorTok =: color "#b4637a" <>
            OtherTok =: color "#907aa9" <>
            VariableTok =: color "#907aa9"
        defaultColor = toColor @String "#575279"
        backgroundColor = toColor @String "#faf4ed"
        lineNumberColor = Nothing
        lineNumberBackgroundColor = Nothing
        color c = defStyle { tokenColor = toColor @String c }

        (=:) :: TokenType -> TokenStyle -> Map TokenType TokenStyle
        (=:) = Data.Map.singleton

-- dataCompiler :: (FromJSON a, Media a) => Compiler (Item a)
-- dataCompiler = do
--     content <- getResourceLBS
--     return (fromRight . decodeEither' . toStrict <$> content)
--     where
--     fromRight (Right x) = x
--     fromRight _ = error "fromRight"

config :: Configuration
config = defaultConfiguration
           { destinationDirectory = "docs"
           }

tocTemplate :: Pandoc.Template Text
tocTemplate = either error id . runIdentity . Pandoc.compileTemplate "" $ T.unlines
  [ "<div class=\"toc\"><div class=\"header\">Contents</div>"
  ,     "$toc$"
  , "</div>"
  , "$body$"
  ]

feedConfiguration :: FeedConfiguration
feedConfiguration = FeedConfiguration
    { feedTitle       = "Romes' Blog RSS Feed"
    , feedDescription = "Romes' Blog RSS Feed"
    , feedAuthorName  = "Rodrigo Mesquita"
    , feedAuthorEmail = "rodrigo.m.mesquita@gmail.com"
    , feedRoot        = "https://blog.romes.pt"
    }

renderTagCloudLink :: Double -> Double -> String -> String -> Int -> Int -> Int -> String
renderTagCloudLink minSize maxSize tag url count min' max' =
    -- Inlined from Hakyll
    -- Show the relative size of one 'count' in percent
    let diff     = 1 + fromIntegral max' - fromIntegral min'
        relative = (fromIntegral count - fromIntegral min') / diff
        size     = floor $ minSize + relative * (maxSize - minSize) :: Int
    in renderHtml $
        H.li ! class_ ("tag-" <> fromString tag) $ do
          "#"
          H.a ! style (toValue $ "font-size: " ++ show size ++ "%")
              ! href (toValue url)
              $ toHtml tag

----- Utils -------------------------------------------------------------------

headField :: String -> [String] -> Context a
headField _ [] = mempty
headField s (x:_) = constField s x

data Album = Album {
    title    :: String,
    year     :: Integer,
    artist   :: String,
    mark     :: Bool,
    date     :: Day
} deriving (Show, Eq, Generic)
  deriving anyclass FromJSON

data Publication
    = Publication
    { title      :: String
    , authors    :: String
    , abstract   :: String
    , year       :: Int
    , url        :: String
    , conference :: String
    , notes      :: Maybe String
    , video      :: Maybe String
    } deriving (Show, Eq, Generic)
      deriving anyclass FromJSON

readItemsList :: forall a. FromJSON a => Compiler [Item a]
readItemsList = do
    itemBody <$> getResourceLBS
      >>= either (throwError . pure . show) pure .
          Y.decodeEither' @[a] . LBS.toStrict
      >>= traverse makeItem
