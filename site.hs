--------------------------------------------------------------------------------
{-# LANGUAGE OverloadedStrings #-}

import Data.Functor.Identity (runIdentity)
import Data.Text (Text)
import qualified Data.Text as T
import Hakyll
import Skylighting (Style, monochrome, styleToCss)
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeBaseName)

import Text.Pandoc.Options ( ReaderOptions (..)
                           , WriterOptions (..)
                           , HTMLMathMethod (..))
import qualified Text.Pandoc.Templates as Pandoc
import Text.Pandoc.Extensions

--------------------------------------------------------------------------------
pandocCodeStyle :: Style
pandocCodeStyle = monochrome

tocTemplate :: Pandoc.Template Text
tocTemplate =
  either error id . runIdentity . Pandoc.compileTemplate "" $
    T.unlines
      [ "<div class=\"toc\">"
      , "$if(toc)$<h2 class=\"tocheader\">Contents</h2>$endif$"
      , "$toc$"
      , "</div>"
      , "$body$"
      ]

extraExts :: Extensions
extraExts = extensionsFromList
            [ Ext_tex_math_dollars
            , Ext_tex_math_double_backslash
            , Ext_inline_code_attributes
            ]

pandocCompilerWithOpts :: Compiler (Item String)
pandocCompilerWithOpts =
  pandocCompilerWith
    defaultHakyllReaderOptions
      { readerExtensions = readerExtensions defaultHakyllReaderOptions
                           <> extraExts
      }
    defaultHakyllWriterOptions
      { writerTableOfContents = True
      , writerNumberSections = True
      , writerTOCDepth = 2
      , writerTemplate = Just tocTemplate
      , writerHTMLMathMethod = MathJax ""
      , writerExtensions = getDefaultExtensions "ipynb"
      , writerHighlightStyle   = Just pandocCodeStyle
      }

pageTitleField :: Context String
pageTitleField = field "pageTitle" $ \item -> do
  metadata <- getMetadata (itemIdentifier item)
  case lookupString "title" metadata of
    Just title -> return title
    Nothing ->
      return $ takeBaseName $ toFilePath $ itemIdentifier item

postCtx :: Context String
postCtx =
  dateField "date" "%Y-%m-%d"
    <> pageTitleField
    <> defaultContext

siteCtx :: Context String
siteCtx = pageTitleField <> defaultContext

main :: IO ()
main = do
  createDirectoryIfMissing True "_site/css"
  writeFile "_site/css/syntax.css" $ styleToCss pandocCodeStyle

  hakyll $ do
    match "images/**" $ do
      route idRoute
      compile copyFileCompiler

    match "favicon.svg" $ do
      route idRoute
      compile copyFileCompiler

    match "css/*" $ do
      route idRoute
      compile copyFileCompiler

    match "js/*" $ do
      route idRoute
      compile copyFileCompiler

    match "files/*" $ do
      route idRoute
      compile copyFileCompiler

    match "posts/*" $ do
      route $ setExtension "html"
      compile $
        pandocCompilerWithOpts
          >>= loadAndApplyTemplate "templates/post.html" postCtx
          >>= saveSnapshot "content"
          >>= loadAndApplyTemplate "templates/default.html" postCtx
          >>= relativizeUrls

    match "pages/*" $ do
      route $ setExtension "html"
      compile $
        pandocCompilerWithOpts
          >>= loadAndApplyTemplate "templates/default.html" siteCtx
          >>= relativizeUrls

    create ["archive.html"] $ do
      route $ constRoute "pages/archive.html"
      compile $ do
        posts <- recentFirst =<< loadAll "posts/*"
        let archiveCtx =
              listField "posts" postCtx (return posts)
                <> constField "title" "archives"
                <> constField "pageTitle" "archives"
                <> siteCtx

        makeItem ""
          >>= loadAndApplyTemplate "templates/archive.html" archiveCtx
          >>= loadAndApplyTemplate "templates/default.html" archiveCtx
          >>= relativizeUrls

    match "index.html" $ do
      route idRoute
      compile $ do
        posts <- fmap (take 5) . recentFirst =<< loadAll "posts/*"
        let indexCtx =
              listField "posts" postCtx (return posts)
                <> constField "isIndex" "true"
                <> siteCtx

        getResourceBody
          >>= applyAsTemplate indexCtx
          >>= loadAndApplyTemplate "templates/default.html" indexCtx
          >>= relativizeUrls

    match "templates/*" $ compile templateBodyCompiler

    create ["css/syntax.css"] $ do
      route idRoute
      compile $ do
        makeItem $ styleToCss pandocCodeStyle

    match "_headers" $ do
      route idRoute
      compile copyFileCompiler

    create ["feed"] $ do
      route idRoute
      compile $ do
        let feedCtx = postCtx <> bodyField "description"
        posts <- fmap (take 3) . recentFirst =<<
          loadAllSnapshots "posts/*" "content"
        renderRss feedConfig feedCtx posts
          where
            feedConfig =
              FeedConfiguration
              { feedTitle       = "esrh.me"
              , feedAuthorEmail = "esrh@esrh.me"
              , feedRoot        = "https://esrh.me"
              , feedDescription = "esrh blog feed"
              , feedAuthorName = "Eshan Ramesh"
              }
