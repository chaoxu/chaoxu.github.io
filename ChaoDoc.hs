{-# LANGUAGE OverloadedStrings #-}
module ChaoDoc ( chaoDocRead, chaoDocWrite, theoremFilter, chaoDocInline, chaoDocPlainText, chaoDocSummary) where
import Text.Pandoc
import Text.Regex (mkRegex, matchRegex)
import Data.Maybe
import Text.Pandoc.Writers.HTML
import Data.Text (Text, unpack, pack)
import qualified Data.Text as T
import Data.Set (insert)
import System.Environment (getArgs)
import System.IO.Unsafe
import Data.Array((!))
import Data.Bits((.|.))
import Data.Either
import Text.Pandoc.Builder
import Text.Pandoc.Walk (walk,walkM,query)
import Text.Pandoc.Definition
import Data.List
import qualified Data.Map as M
import Control.Monad.State

setMeta key val (Pandoc (Meta ms) bs) = Pandoc (Meta $ M.insert key val ms) bs

-- On mac, please do `export LANG=C` before using this thing
chaoDocRead = def{readerExtensions = enableExtension Ext_tex_math_double_backslash $
                                     enableExtension Ext_tex_math_single_backslash $ 
                                     enableExtension Ext_raw_tex $ pandocExtensions}
chaoDocWrite = def{writerHTMLMathMethod = KaTeX "",
                   -- writerHtml5          = True,
                   --writerHighlightStyle = Just syntaxHighlightingStyle,
                   writerNumberSections = True}

chaoDocToPandoc :: Text -> Pandoc
chaoDocToPandoc x = fromRight (Pandoc nullMeta []) $ runPure (readMarkdown chaoDocRead x)

blockToInlines :: Block -> [Inline]
blockToInlines (Para inls)  = inls
blockToInlines (Plain inls) = inls
blockToInlines _            = []

pandocToInline :: Pandoc -> [Inline]
pandocToInline (Pandoc _ bs) = concatMap blockToInlines bs

plainInline :: Inline -> Text
plainInline (Str s)                   = s
plainInline Space                     = " "
plainInline SoftBreak                 = " "
plainInline LineBreak                 = " "
plainInline (Code _ s)                = s
plainInline (Math _ tex)              = mathToPlain tex
plainInline (Emph inls)               = T.concat (map plainInline inls)
plainInline (Strong inls)             = T.concat (map plainInline inls)
plainInline (Strikeout inls)          = T.concat (map plainInline inls)
plainInline (Superscript inls)        = T.concat (map plainInline inls)
plainInline (Subscript inls)          = T.concat (map plainInline inls)
plainInline (SmallCaps inls)          = T.concat (map plainInline inls)
plainInline (Quoted SingleQuote inls) = "'" <> T.concat (map plainInline inls) <> "'"
plainInline (Quoted DoubleQuote inls) = "\"" <> T.concat (map plainInline inls) <> "\""
plainInline (Span _ inls)             = T.concat (map plainInline inls)
plainInline (Link _ inls _)           = T.concat (map plainInline inls)
plainInline (Cite _ inls)             = T.concat (map plainInline inls)
plainInline _                         = ""

mathToPlain :: Text -> Text
mathToPlain = collapseSpaces . cleanDelims . applySubs
  where
    applySubs t = foldl (\acc (a, b) -> T.replace a b acc) t
      [ ("\\mathbb{R}", "ℝ")
      , ("\\mathbb{Z}", "ℤ")
      , ("\\mathbb{N}", "ℕ")
      , ("\\mathbb{C}", "ℂ")
      , ("\\mathbb{F}", "𝔽")
      , ("\\R", "ℝ")
      , ("\\Z", "ℤ")
      , ("\\N", "ℕ")
      , ("\\C", "ℂ")
      , ("\\F", "𝔽")
      , ("\\lcm", "lcm")
      , ("\\gcd", "gcd")
      , ("\\mex", "mex")
      , ("\\dist", "dist")
      , ("\\infty", "∞")
      , ("\\lceil", "⌈")
      , ("\\rceil", "⌉")
      , ("\\lfloor", "⌊")
      , ("\\rfloor", "⌋")
      , ("\\left", "")
      , ("\\right", "")
      , ("\\sigma", "σ")
      , ("\\alpha", "α")
      , ("\\beta", "β")
      , ("\\varepsilon", "ε")
      , ("\\epsilon", "ε")
      , ("\\eps", "ε")
      , ("\\lambda", "λ")
      , ("\\pi", "π")
      , ("\\theta", "θ")
      , ("\\Delta", "Δ")
      , ("\\leq", "≤")
      , ("\\le", "≤")
      , ("\\geq", "≥")
      , ("\\ge", "≥")
      , ("\\neq", "≠")
      , ("\\ne", "≠")
      , ("\\times", "×")
      , ("\\cdot", "·")
      , ("_∞", "∞")
      , ("_0", "₀")
      , ("_1", "₁")
      , ("_2", "₂")
      , ("_3", "₃")
      , ("_4", "₄")
      , ("_5", "₅")
      , ("_6", "₆")
      , ("_7", "₇")
      , ("_8", "₈")
      , ("_9", "₉")
      , ("^0", "⁰")
      , ("^1", "¹")
      , ("^2", "²")
      , ("^3", "³")
      , ("^n", "ⁿ")
      , ("{", "")
      , ("}", "")
      ]
    cleanDelims = T.replace "⌈ " "⌈" . T.replace " ⌉" "⌉" . T.replace "⌊ " "⌊" . T.replace " ⌋" "⌋"
    collapseSpaces = T.unwords . T.words

chaoDocPlainText :: Text -> String
chaoDocPlainText x = unpack $ T.unwords $ T.words $ T.concat $ map plainInline $ pandocToInline $ chaoDocToPandoc x

chaoDocSummary :: Int -> Text -> String
chaoDocSummary maxLen x =
    let Pandoc _ bs = chaoDocToPandoc x
        paras = concatMap extractPara bs
        texts = if null paras then concatMap extractAny bs else paras
        joined = T.unwords $ T.words $ T.intercalate " " texts
    in unpack $ truncateSummary maxLen joined
  where
    extractPara (Para inls)    = [T.concat (map plainInline inls)]
    extractPara (Plain inls)   = [T.concat (map plainInline inls)]
    extractPara (Div _ inner)  = concatMap extractPara inner
    extractPara _              = []
    extractAny (BlockQuote inner)    = concatMap extractAny inner
    extractAny (BulletList items)    = concatMap (concatMap extractAny) items
    extractAny (OrderedList _ items) = concatMap (concatMap extractAny) items
    extractAny b                     = extractPara b
    truncateSummary n t
      | T.length t <= n = t
      | otherwise =
          let prefix = T.take (n - 1) t
              (before, _) = T.breakOnEnd " " prefix
              trimmed = if T.length before >= n `div` 2 then T.stripEnd before else prefix
              clean = T.dropWhileEnd (`elem` (",;:-(" :: String)) trimmed
          in (if T.null clean then prefix else clean) <> "…"

writeDocT :: Pandoc -> Text
writeDocT x = fromRight "" $ runPure $ writeHtml5String chaoDocWrite x

chaoDocInline :: Text -> String
chaoDocInline x = removeP $ unpack $ writeDocT $ chaoDocToPandoc x
  where removeP x = drop 3 (take (length x - 4) x) 

incrementalBlock = ["Theorem",
                  "Conjecture",
                  "Definition",
                  "Example",
                  "Lemma",
                  "Problem",
                  "Proposition",
                  "Corollary",
                  "定理",
                  "猜想",
                  "定义",
                  "例",
                  "引理",
                  "问题",
                  "命题",
                  "推论"]
otherBlock = ["Proof","Remark","证明","备注"]             
theoremClasses = incrementalBlock ++ otherBlock

-- create a filter for theorems
getClass :: Attr -> [Text]
getClass (_,c,_) = c

addClass :: Attr -> Text -> Attr
addClass (a,b,c) d = (a,d:b,c)

addAttr :: Attr -> Text -> Text -> Attr
addAttr (a,b,c) x y = (a,b,(x,y):c)

dropAttr :: Attr -> Text -> Attr
dropAttr (a,b,c) x = (a,b,filter ((/= x) . fst) c)

-- For each theorem, add a number, and also add add class theorem
preprocessTheorems :: Block -> State Int Block
preprocessTheorems (Div attr xs) 
 | isIncremental = do
          curId <- get
          put (curId + 1)
          return $ Div (addAttr attr' "data-index" (pack $ show curId)) xs
 | isOtherBlock = return $ Div attr' xs
 | otherwise = return (Div attr xs)
 where isIncremental= getClass attr `intersect` incrementalBlock /= []
       isOtherBlock= getClass attr `intersect` otherBlock /= []
       theoremType = head (getClass attr `intersect` theoremClasses)
       attr' = addAttr attr "data-type" theoremType
preprocessTheorems x = return x

theoremFilter :: Pandoc -> Pandoc
theoremFilter doc = walk makeTheorem $ autorefFilter $ evalState (walkM preprocessTheorems doc) 1

--    [index, type, id]
theoremIndex :: Block -> [(Text, (Text, Text))]
theoremIndex (Div attr xs) 
 | isNothing t = []
 | isIncremental = [(id,(fromJust t,fromJust index))]
 | otherwise = []
 where (id,_,parm) = attr
       t = lookup "data-type" parm
       index = lookup "data-index" parm
       isIncremental = fromJust t `elem` incrementalBlock
theoremIndex _ = []

autoref :: [(Text, (Text, Text))] -> Inline -> Inline
autoref x (Cite citations inlines)
 | valid     = Link nullAttr [Str linkTitle] ("#" <> citeid, linkTitle)
 | otherwise = Cite citations inlines
 where citeid = citationId $ head citations 
       valid = citeid `elem` map fst x
       (theoremType,num) = fromJust $ lookup citeid x
       linkTitle = theoremType <> " " <> num
autoref _ y = y

autorefFilter :: Pandoc -> Pandoc
autorefFilter x = walk (autoref links) x
 where links = query theoremIndex x


makeTheorem :: Block -> Block
makeTheorem (Div attr xs)
 | isNothing t = Div attr xs
 | otherwise = Div (addClass (dropAttr attr "title") "theorem-environment") (Plain [header]:xs)
 where (_,_,parm) = attr 
       t = lookup "data-type" parm
       name = lookup "title" parm
       index = lookup "data-index" parm
       header = Span (addClass nullAttr "theorem-header") [typetext,indextext,nametext]
       typetext = Span (addClass nullAttr "type") [Str $ fromJust t]
       indextext = if isNothing index 
                      then Str ""
                      else Span (addClass nullAttr "index") [Str $ fromJust index]
       nametext = if isNothing name
                     then Str ""
                     else Span (addClass nullAttr "name") (pandocToInline $ chaoDocToPandoc $ fromJust name) -- titles should be rich
makeTheorem x = x
