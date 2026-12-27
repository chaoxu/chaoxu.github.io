--------------------------------------------------------------------------------
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE PatternSynonyms #-}
import           Data.Monoid (mappend, Monoid (..))
import           Hakyll
import           Hakyll.Core.Compiler
import           Hakyll.Web.Html
import           System.FilePath.Posix
import           Text.Pandoc
import           ChaoDoc
import           Control.Monad
import           Control.Applicative        ((<$>), Alternative (..), (<$>))
import           Data.Maybe
import           Data.Monoid
import           Data.Text (Text, unpack, pack)
import qualified Data.Text as T
import qualified Data.Map as M
import           Hakyll.Web.Pandoc.Biblio 
-- import qualified Text.CSL as CSL
import           Text.Pandoc.Options
import           Text.Pandoc.Citeproc
import           System.IO.Unsafe
import           Data.Either
--------------------------------------------------------------------------------

cslFile = "bib_style.csl" 
bibFile = "reference.bib" 
-- Must change the main matches

main :: IO ()
main = hakyll $ do
    -- static resources
    match (fromList idPages) $ do
        route   idRoute
        compile copyFileCompiler
    -- css
    match "css/*" $ do
        route   idRoute
        compile compressCssCompiler
    -- pages
    match "pages/*.md" $ do
        route   $ setExtension ".html"
        compile $ do
            chinese <- matches "pages/*-cn*.md" <$> getUnderlying
            let layout = if chinese then "templates/cndefault.html" else "templates/default.html"
                ctx = if chinese then cnPostCtx else postCtx
            chaoDocCompiler
              >>= loadAndApplyTemplate layout ctx
              >>= markActiveNav
              >>= katexFilter
    -- some pages not in pages for some reason (looking at you, README.md, 404.md)
    match "*.md" $ do
        route   $ setExtension ".html"
        compile $ do 
            chaoDocCompiler
              >>= loadAndApplyTemplate "templates/default.html" postCtx
              >>= markActiveNav
              >>= katexFilter
    -- posts
    match "posts/*.md" $ do
        route   $ setExtension ".html"
        compile $ do
            chaoDocCompiler
                >>= loadAndApplyTemplate "templates/post.html" postCtx
                >>= saveSnapshot "content"
                >>= loadAndApplyTemplate "templates/default.html" postCtx
                >>= markActiveNav
                >>= katexFilter

    -- cnposts
    match "cnposts/*.md" $ do
        route   $ setExtension ".html"
        compile $ do
            chaoDocCompiler
                >>= loadAndApplyTemplate "templates/cnpost.html" cnPostCtx
                >>= saveSnapshot "content"
                >>= loadAndApplyTemplate "templates/cndefault.html" cnPostCtx
                >>= markActiveNav
                >>= katexFilter

    -- drafts
    {-
    match "drafts/*.md" $ do
        route $ setExtension "html"
        compile $ (loadAndApplyTemplate "templates/post.html"    postCtx)
            >>= loadAndApplyTemplate "templates/default.html" postCtx
        --    >>= relativizeUrls
    -}
    -- raw posts
    {-match "posts/*" $ version "raw" $ do
        route   idRoute
        compile copyFileCompiler
    -}
    -- raw files
    match "files/**" $ version "raw" $ do
        route   idRoute
        compile copyFileCompiler
    -- sitemap
    
    create ["sitemap.xml"] $ do
        route idRoute
        compile $ do
            pages <- loadAll ("posts/*.md" .||. "cnposts/*.md"
                              .||. ("pages/*.md" .&&. complement "pages/math-harness.md")
                              .||. fromList ["blog.html", "cnblog.html"])
            let sitemapCtx = listField "pages" postCtx (return pages)
            makeItem ""
                >>= loadAndApplyTemplate "templates/sitemap.xml" sitemapCtx

    -- rss 
    create ["rss.xml"] $ do
        route idRoute
        compile $ do
            let feedCtx = plainTitleField "title" <> postCtx <> bodyField "description"
            posts <- fmap (take 10) . recentFirst =<<
                loadAllSnapshots "posts/*" "content"
            mapM feedItem posts >>= renderRss feedConfiguration feedCtx

    -- cnrss 
    create ["cnrss.xml"] $ do
        route idRoute
        compile $ do
            let feedCtx = plainTitleField "title" <> postCtx <> bodyField "description"
            posts <- fmap (take 10) . recentFirst =<<
                loadAllSnapshots "cnposts/*" "content"
            mapM feedItem posts >>= renderRss feedConfiguration feedCtx

    -- Index
    match "blog.html" $ do
        route idRoute
        compile $ do
            let indexCtx = field "posts" $ \_ ->
                                postList recentFirst

            getResourceBody
                >>= applyAsTemplate indexCtx
                >>= loadAndApplyTemplate "templates/default.html" postCtx
                >>= markActiveNav
                >>= katexFilter
            --    >>= relativizeUrls

    -- Index
    match "cnblog.html" $ do
        route idRoute
        compile $ do
            let indexCtx = field "cnposts" $ \_ ->
                                cnpostList recentFirst

            getResourceBody
                >>= applyAsTemplate indexCtx
                >>= loadAndApplyTemplate "templates/cndefault.html" cnPostCtx
                >>= markActiveNav
                >>= katexFilter

    -- bib

    match "bib_style.csl" $ compile cslCompiler
    match "reference.bib" $ compile biblioCompiler

    match "templates/*" $ compile templateCompiler

katexFilter = withItemBody (unixFilter "node" ["render-math.cjs"])

-- RSS readers may resolve fragment links against their own document.
-- Native MathML also keeps feed formulas independent of the site stylesheet.
feedItem :: Item String -> Compiler (Item String)
feedItem item = do
    routePath <- getRoute (itemIdentifier item)
    path <- maybe (fail "Missing feed item route") return routePath
    let root = feedRoot feedConfiguration
        absolute ('#':anchor) = root ++ toUrl path ++ "#" ++ anchor
        absolute ('/':'/':rest) = "https://" ++ rest
        absolute ('/':rest) = root ++ "/" ++ rest
        absolute url = url
    withItemBody (unixFilter "node" ["render-math.cjs", "--feed"] . withUrls absolute) item

idPages = ["favicon.ico",
           "googled46bf4e1cd540289.html",
           "CNAME",
           "robots.txt",
           "pages/tools.html",
           "index.html",
           ".nojekyll",
           "docmath.js"]

markActiveNav :: Item String -> Compiler (Item String)
markActiveNav item = do
    routePath <- getRoute (itemIdentifier item)
    return $ case routePath of
        Just path -> fmap (setActiveNavLink (toUrl path)) item
        Nothing   -> item

setActiveNavLink :: String -> String -> String
setActiveNavLink url html =
    let doc = pack html
        (before, rest) = T.breakOn "<nav class=\"pf-essay-navlinks\"" doc
    in if T.null rest
       then html
       else
           let (navPart, after) = T.breakOn "</nav>" rest
               target = pack ("href=\"" ++ url ++ "\"")
               replacement = target <> " aria-current=\"page\""
           in unpack (before <> T.replace target replacement navPart <> after)

metaDescriptionField :: String -> String -> Context String
metaDescriptionField fallback key = field key $ \i -> do
    explicit <- getMetadataField (itemIdentifier i) "description"
    case explicit of
        Just d | not (null (trim d)) -> return (escapeHtml (trim d))
        _ -> do
            raw <- getResourceBody
            let summary = chaoDocSummary 160 (pack (itemBody raw))
            return $ escapeHtml (if null summary then fallback else summary)

plainTitleField :: String -> Context String
plainTitleField key = field key $ \i -> do
    value <- getMetadataField (itemIdentifier i) "title"
    case value of
        Just v  -> return (chaoDocPlainText (pack v))
        Nothing -> empty

htmlTitleField :: Context String 
htmlTitleField = Context $ \k _ i -> 
    if (k /= "htmltitle")
    then do empty
    else do value <- getMetadataField (itemIdentifier i) "title"
            return $ StringField (maybe "" (escapeHtml . chaoDocPlainText . pack) value)
                                                                    
betterTitleField :: Context String
betterTitleField = Context $ \k _ i -> 
    if (k /= "richtitle")
    then do empty
    else do value <- getMetadataField (itemIdentifier i) "title"
            return $ StringField (chaoDocInline $ if isNothing value then "" else (pack $ fromJust value))

sourceField key = field key $
    fmap (maybe empty (sourceUrl . toUrl)) . getRoute . itemIdentifier

sourceUrl xs = (take (length xs - 4) xs) ++ "md"

feedConfiguration :: FeedConfiguration
feedConfiguration = FeedConfiguration
  { feedTitle = "The Art Gallery Guardian"
  , feedDescription = "Mostly notes on algorithms"
  , feedAuthorName = "Chao Xu"
  , feedAuthorEmail = "mgcclx@gmail.com"
  , feedRoot = "https://chaoxu.prof"}

--------------------------------------------------------------------------------
postCtx :: Context String 
postCtx =
    metaDescriptionField "The Art Gallery Guardian" "metaDescription" `mappend`
    sourceField "source"  `mappend`
    dateField "date" "%F" `mappend`
    bodyField     "body"  `mappend`
    betterTitleField      `mappend`
    htmlTitleField        `mappend`
    defaultContext        `mappend`
    constField "tags"  "" `mappend`
    missingField

cnPostCtx :: Context String
cnPostCtx =
    metaDescriptionField "艺术画廊守护者" "metaDescription" `mappend`
    postCtx
--------------------------------------------------------------------------------
postList :: ([Item String] -> Compiler [Item String]) -> Compiler String 
postList sortFilter = do
    posts   <- sortFilter =<< loadAll (("posts/*" .||. "pages/ihg-point-value.md") .&&. hasNoVersion)
    itemTpl <- loadBody "templates/post-item.html"
    list    <- applyTemplateList itemTpl postCtx posts
    return list

--------------------------------------------------------------------------------
cnpostList :: ([Item String] -> Compiler [Item String]) -> Compiler String 
cnpostList sortFilter = do
    posts   <- sortFilter =<< loadAll ("cnposts/*" .&&. hasNoVersion)
    itemTpl <- loadBody "templates/post-item.html"
    list    <- applyTemplateList itemTpl postCtx posts
    return list


--------------------------------------------------------------------------------
chaoDocCompiler :: Compiler (Item String)
chaoDocCompiler = do
    getResourceBody >>=
        myReadPandocBiblio chaoDocRead (pack cslFile) (pack bibFile) theoremFilter >>=
        return . fmap demoteHeaders . writePandocWith chaoDocWrite

-- chaoDocCompiler = pandocCompilerWithTransform chaoDocRead chaoDocWrite theoremFilter

addMeta name value (Pandoc meta a) =
  let prevMap = unMeta meta
      newMap = M.insert name value prevMap
      newMeta = Meta newMap
  in  Pandoc newMeta a

myReadPandocBiblio :: ReaderOptions
                   -> Text  -- csl file name
                   -> Text
                   -> (Pandoc -> Pandoc)           -- apply a filter before citeproc
                   -> Item String
                   -> Compiler (Item Pandoc)
myReadPandocBiblio ropt csl biblio filter item  = do
    -- Parse CSL file, if given
    -- style <- unsafeCompiler $ CSL.readCSLFile Nothing . toFilePath . itemIdentifier $ csl

    -- We need to know the citation keys, add then *before* actually parsing the
    -- actual page. If we don't do this, pandoc won't even consider them
    -- citations!
    -- let Biblio refs = itemBody biblio
    pandoc <- itemBody <$> readPandocWith ropt item
    let pandoc' = fromRight pandoc $ unsafePerformIO $ runIO $ processCitations $ addMeta "bibliography" (MetaList [MetaString biblio]) $ 
                  addMeta "csl" (MetaString csl) $ 
                  addMeta "link-citations" (MetaBool True) $ 
                  addMeta "reference-section-title" (MetaInlines [Str "References"]) $
                  filter pandoc -- here's the change
    --let a x = itemSetBody (pandoc' x) 
    return $ fmap (const pandoc') item
