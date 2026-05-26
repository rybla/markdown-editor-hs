{-# LANGUAGE PatternSynonyms #-}
module Lib
  ( EditorState(..)
  , initialState
  , handleKey
  , handleChar
  , highlightLine
  , HighlightedToken(..)
  , BlockNode(..)
  , InlineNode(..)
  , FragmentStyle(..)
  , Fragment(..)
  , LayoutWord(..)
  , parseMarkdown
  , replaceItem
  , runEditor
  ) where

import Raylib.Core
  ( initWindow
  , closeWindow
  , windowShouldClose
  , beginDrawing
  , endDrawing
  , clearBackground
  , getMouseWheelMove
  , getMouseX
  , getScreenWidth
  , getScreenHeight
  , beginScissorMode
  , endScissorMode
  , getTime
  , setConfigFlags
  , getCharPressed
  , getKeyPressed
  )
import Raylib.Core.Text (getFontDefault, drawTextEx, measureTextEx)
import Raylib.Core.Shapes (drawRectangle, drawLine)
import Raylib.Types hiding (Image)
import qualified Raylib.Util.Colors as Colors

import Commonmark
  ( IsBlock(..)
  , IsInline(..)
  , Rangeable(..)
  , HasAttributes(..)
  , SourceRange
  , Attributes
  , ListType(..)
  , ListSpacing(..)
  , Format(..)
  , ParseError
  , commonmark
  )

import Control.Monad (foldM, foldM_, when, void)
import Data.Char (chr)
import Data.List (isPrefixOf)
import qualified Data.Text as T

--------------------------------------------------------------------------------
-- 1. Custom Markdown AST for Commonmark
--------------------------------------------------------------------------------

data InlineNode
  = InlineSeq [InlineNode]
  | LineBreak
  | SoftBreak
  | Str T.Text
  | Entity T.Text
  | EscapedChar Char
  | Emph InlineNode
  | Strong InlineNode
  | Link T.Text T.Text InlineNode
  | Image T.Text T.Text InlineNode
  | Code T.Text
  | RawInline Format T.Text
  deriving (Show, Eq)

instance Semigroup InlineNode where
  InlineSeq xs <> InlineSeq ys = InlineSeq (xs ++ ys)
  InlineSeq xs <> y = InlineSeq (xs ++ [y])
  x <> InlineSeq ys = InlineSeq (x : ys)
  x <> y = InlineSeq [x, y]

instance Monoid InlineNode where
  mempty = InlineSeq []

instance Rangeable InlineNode where
  ranged _ x = x

instance HasAttributes InlineNode where
  addAttributes _ x = x

instance IsInline InlineNode where
  lineBreak = LineBreak
  softBreak = SoftBreak
  str = Str
  entity = Entity
  escapedChar = EscapedChar
  emph = Emph
  strong = Strong
  link = Link
  image = Image
  code = Code
  rawInline = RawInline

data BlockNode
  = BlockSeq [BlockNode]
  | Paragraph InlineNode
  | Plain InlineNode
  | ThematicBreak
  | BlockQuote BlockNode
  | CodeBlock T.Text T.Text
  | Heading Int InlineNode
  | RawBlock Format T.Text
  | ReferenceLinkDefinition T.Text (T.Text, T.Text)
  | List ListType ListSpacing [BlockNode]
  deriving (Show, Eq)

instance Semigroup BlockNode where
  BlockSeq xs <> BlockSeq ys = BlockSeq (xs ++ ys)
  BlockSeq xs <> y = BlockSeq (xs ++ [y])
  x <> BlockSeq ys = BlockSeq (x : ys)
  x <> y = BlockSeq [x, y]

instance Monoid BlockNode where
  mempty = BlockSeq []

instance Rangeable BlockNode where
  ranged _ x = x

instance HasAttributes BlockNode where
  addAttributes _ x = x

instance IsBlock InlineNode BlockNode where
  paragraph = Paragraph
  plain = Plain
  thematicBreak = ThematicBreak
  blockQuote = BlockQuote
  codeBlock = CodeBlock
  heading = Heading
  rawBlock = RawBlock
  referenceLinkDefinition = ReferenceLinkDefinition
  list = List

parseMarkdown :: String -> Either ParseError BlockNode
parseMarkdown content = commonmark "editor_input" (T.pack content)

--------------------------------------------------------------------------------
-- 2. State Representation & Transitions
--------------------------------------------------------------------------------

data EditorState = EditorState
  { editorLines    :: [String]
  , cursorRow      :: Int
  , cursorCol      :: Int
  , scrollYEditor  :: Float
  , scrollYPreview :: Float
  } deriving (Show, Eq)

initialState :: EditorState
initialState = EditorState
  { editorLines    = ["# Markdown Editor", "", "Welcome! This is a real-time markdown editor written in Haskell.", "It features syntax highlighting and auto-wrapped live preview.", "", "## Interactive Styling", "- **Bold text** will draw bright and faux-bolded.", "- *Italic text* has a beautiful emerald hue.", "- `inline code` displays inside soft rose pills.", "", "> Blockquotes render with a premium indigo left-border accent.", "", "```haskell", "main :: IO ()", "main = putStrLn \"Hello World!\"", "```"]
  , cursorRow      = 0
  , cursorCol      = 0
  , scrollYEditor  = 0.0
  , scrollYPreview = 0.0
  }

replaceItem :: Int -> a -> [a] -> [a]
replaceItem idx val xs = take idx xs ++ [val] ++ drop (idx + 1) xs

handleChar :: Char -> EditorState -> EditorState
handleChar c state@EditorState{..} =
  let currLine = editorLines !! cursorRow
      (left, right) = splitAt cursorCol currLine
      newLine = left ++ [c] ++ right
      newLines = replaceItem cursorRow newLine editorLines
  in state
       { editorLines = newLines
       , cursorCol = cursorCol + 1
       }

handleKey :: KeyboardKey -> EditorState -> EditorState
handleKey key state@EditorState{..} = case key of
  KeyBackspace ->
    if cursorCol > 0
      then
        let currLine = editorLines !! cursorRow
            (left, right) = splitAt cursorCol currLine
            newLine = init left ++ right
            newLines = replaceItem cursorRow newLine editorLines
        in state
             { editorLines = newLines
             , cursorCol = cursorCol - 1
             }
      else if cursorRow > 0
        then
          let prevLine = editorLines !! (cursorRow - 1)
              currLine = editorLines !! cursorRow
              newLine = prevLine ++ currLine
              newLines = take (cursorRow - 1) editorLines ++ [newLine] ++ drop (cursorRow + 1) editorLines
          in state
               { editorLines = newLines
               , cursorRow = cursorRow - 1
               , cursorCol = length prevLine
               }
        else state

  KeyDelete ->
    let currLine = editorLines !! cursorRow
    in if cursorCol < length currLine
         then
           let (left, right) = splitAt cursorCol currLine
               newLine = left ++ drop 1 right
               newLines = replaceItem cursorRow newLine editorLines
           in state { editorLines = newLines }
         else if cursorRow < length editorLines - 1
           then
             let nextLine = editorLines !! (cursorRow + 1)
                 newLine = currLine ++ nextLine
                 newLines = take cursorRow editorLines ++ [newLine] ++ drop (cursorRow + 2) editorLines
             in state { editorLines = newLines }
           else state

  KeyEnter ->
    let currLine = editorLines !! cursorRow
        (left, right) = splitAt cursorCol currLine
        newLines = take cursorRow editorLines ++ [left, right] ++ drop (cursorRow + 1) editorLines
    in state
         { editorLines = newLines
         , cursorRow = cursorRow + 1
         , cursorCol = 0
         }

  KeyTab ->
    let currLine = editorLines !! cursorRow
        (left, right) = splitAt cursorCol currLine
        newLine = left ++ "    " ++ right
        newLines = replaceItem cursorRow newLine editorLines
    in state
         { editorLines = newLines
         , cursorCol = cursorCol + 4
         }

  KeyLeft ->
    if cursorCol > 0
      then state { cursorCol = cursorCol - 1 }
      else if cursorRow > 0
        then state
               { cursorRow = cursorRow - 1
               , cursorCol = length (editorLines !! (cursorRow - 1))
               }
        else state

  KeyRight ->
    let currLine = editorLines !! cursorRow
    in if cursorCol < length currLine
         then state { cursorCol = cursorCol + 1 }
         else if cursorRow < length editorLines - 1
           then state
                  { cursorRow = cursorRow + 1
                  , cursorCol = 0
                  }
           else state

  KeyUp ->
    if cursorRow > 0
      then
        let newRow = cursorRow - 1
            newCol = min cursorCol (length (editorLines !! newRow))
        in state { cursorRow = newRow, cursorCol = newCol }
      else state

  KeyDown ->
    if cursorRow < length editorLines - 1
      then
        let newRow = cursorRow + 1
            newCol = min cursorCol (length (editorLines !! newRow))
        in state { cursorRow = newRow, cursorCol = newCol }
      else state

  KeyHome ->
    state { cursorCol = 0 }

  KeyEnd ->
    state { cursorCol = length (editorLines !! cursorRow) }

  KeyPageUp ->
    let newRow = max 0 (cursorRow - 10)
        newCol = min cursorCol (length (editorLines !! newRow))
    in state { cursorRow = newRow, cursorCol = newCol }

  KeyPageDown ->
    let newRow = min (length editorLines - 1) (cursorRow + 10)
        newCol = min cursorCol (length (editorLines !! newRow))
    in state { cursorRow = newRow, cursorCol = newCol }

  _ -> state

--------------------------------------------------------------------------------
-- 3. Syntax Highlighting
--------------------------------------------------------------------------------

data HighlightedToken = HighlightedToken
  { tokText  :: String
  , tokColor :: Color
  } deriving (Show, Eq)

highlightLine :: String -> [HighlightedToken]
highlightLine str
  | "#" `isPrefixOf` str = [HighlightedToken str colorHeading]
  | ">" `isPrefixOf` str = [HighlightedToken ">" colorBorder, HighlightedToken (drop 1 str) (Color 147 197 253 255)]
  | otherwise = scanNormal str
  where
    scanNormal "" = []
    scanNormal s
      | "`" `isPrefixOf` s =
          let rest = drop 1 s
          in case break (== '`') rest of
               (codeText, _ : after) ->
                 HighlightedToken "`" (Color 244 63 94 255) :
                 HighlightedToken codeText colorCodeText :
                 HighlightedToken "`" (Color 244 63 94 255) :
                 scanNormal after
               _ -> [HighlightedToken s colorTextNormal]
      | "**" `isPrefixOf` s =
          let rest = drop 2 s
          in case breakOn "**" rest of
               Just (boldText, after) ->
                 HighlightedToken "**" (Color 251 191 36 255) :
                 HighlightedToken boldText colorTextBold :
                 HighlightedToken "**" (Color 251 191 36 255) :
                 scanNormal after
               Nothing -> HighlightedToken "**" colorTextNormal : scanNormal rest
      | "*" `isPrefixOf` s =
          let rest = drop 1 s
          in case break (== '*') rest of
               (italicText, _ : after) ->
                 HighlightedToken "*" (Color 52 211 153 255) :
                 HighlightedToken italicText (Color 167 243 208 255) :
                 HighlightedToken "*" (Color 52 211 153 255) :
                 scanNormal after
               _ -> HighlightedToken "*" colorTextNormal : scanNormal rest
      | otherwise =
          let (normal, rest) = span (\c -> c /= '`' && c /= '*') s
          in HighlightedToken normal colorTextNormal : scanNormal rest

    breakOn :: String -> String -> Maybe (String, String)
    breakOn pat src = go "" src
      where
        go _ "" = Nothing
        go acc s@(x:xs)
          | pat `isPrefixOf` s = Just (reverse acc, drop (length pat) s)
          | otherwise = go (x:acc) xs

--------------------------------------------------------------------------------
-- 4. Automatic Word Wrapping Engine for Live Preview
--------------------------------------------------------------------------------

data FragmentStyle
  = StyleRegular
  | StyleBold
  | StyleItalic
  | StyleBoldItalic
  | StyleCode
  | StyleLink T.Text
  deriving (Show, Eq)

data Fragment = Fragment
  { fragText  :: String
  , fragStyle :: FragmentStyle
  } deriving (Show, Eq)

toFragments :: InlineNode -> [Fragment]
toFragments = go StyleRegular
  where
    go style = \case
      InlineSeq xs -> concatMap (go style) xs
      LineBreak    -> [Fragment "\n" style]
      SoftBreak    -> [Fragment " " style]
      Str t        -> [Fragment (T.unpack t) style]
      Entity t     -> [Fragment (T.unpack t) style]
      EscapedChar c-> [Fragment [c] style]
      Emph x       -> go (mergeStyle style StyleItalic) x
      Strong x     -> go (mergeStyle style StyleBold) x
      Link _ url x -> go (StyleLink url) x
      Image _ _ _  -> []
      Code t       -> [Fragment (T.unpack t) StyleCode]
      RawInline _ t-> [Fragment (T.unpack t) style]

    mergeStyle StyleRegular s = s
    mergeStyle StyleBold StyleItalic = StyleBoldItalic
    mergeStyle StyleItalic StyleBold = StyleBoldItalic
    mergeStyle s _ = s

data LayoutWord = LayoutWord
  { wordText      :: String
  , wordStyle     :: FragmentStyle
  , wordIsSpace   :: Bool
  , wordIsNewline :: Bool
  } deriving (Show, Eq)

fragmentToWords :: Fragment -> [LayoutWord]
fragmentToWords (Fragment "" _) = []
fragmentToWords (Fragment s style)
  | s == "\n" = [LayoutWord "" style False True]
  | otherwise = go s
  where
    go "" = []
    go str =
      let (spaces, rest) = span (== ' ') str
      in if not (null spaces)
         then LayoutWord spaces style True False : go rest
         else
           let (word, rest') = break (== ' ') str
           in LayoutWord word style False False : go rest'

getStyleColor :: FragmentStyle -> Color
getStyleColor = \case
  StyleRegular    -> colorTextNormal
  StyleBold       -> colorTextBold
  StyleItalic     -> Color 167 243 208 255 -- Soft emerald
  StyleBoldItalic -> colorTextBold
  StyleCode       -> colorCodeText
  StyleLink _     -> colorLinkText

layoutWords :: Font -> [LayoutWord] -> Float -> Float -> Float -> Float -> Float -> Bool -> IO Float
layoutWords font wordsList startX startY maxW fontSize lineH isBold = do
  let maxRight = startX + maxW
  let drawW isSp wordStr style curX curY = do
        let color = getStyleColor style
        drawTextEx font wordStr (Vector2 curX curY) fontSize 1.0 color
        when (isBold || style == StyleBold || style == StyleBoldItalic) $
          drawTextEx font wordStr (Vector2 (curX + 1.0) curY) fontSize 1.0 color
        size <- measureTextEx font wordStr fontSize 1.0
        let (Vector2 sx _) = size
        return sx

  let go [] _ curY = return (curY + lineH)
      go (w@LayoutWord{..} : rest) curX curY
        | wordIsNewline =
            go rest startX (curY + lineH)
        | wordIsSpace = do
            spaceSize <- measureTextEx font wordText fontSize 1.0
            let (Vector2 spaceW _) = spaceSize
            if curX + spaceW <= maxRight
              then do
                void $ drawW True wordText wordStyle curX curY
                go rest (curX + spaceW) curY
              else go rest startX (curY + lineH)
        | otherwise = do
            wordSize <- measureTextEx font wordText fontSize 1.0
            let (Vector2 wordW _) = wordSize
            if curX + wordW <= maxRight || curX == startX
              then do
                void $ drawW False wordText wordStyle curX curY
                go rest (curX + wordW) curY
              else do
                void $ drawW False wordText wordStyle startX (curY + lineH)
                go rest (startX + wordW) (curY + lineH)
  go wordsList startX startY

--------------------------------------------------------------------------------
-- 5. Design System: Aesthetic Dark Mode Color Palette
--------------------------------------------------------------------------------

colorBg :: Color
colorBg = Color 15 15 19 255

colorEditorBg :: Color
colorEditorBg = Color 24 24 28 255

colorPreviewBg :: Color
colorPreviewBg = Color 30 30 34 255

colorHeaderBg :: Color
colorHeaderBg = Color 18 18 22 255

colorTextNormal :: Color
colorTextNormal = Color 226 232 240 255

colorTextBold :: Color
colorTextBold = Color 255 255 255 255

colorCodeBg :: Color
colorCodeBg = Color 45 45 55 255

colorCodeText :: Color
colorCodeText = Color 253 164 175 255

colorLinkText :: Color
colorLinkText = Color 56 189 248 255

colorBorder :: Color
colorBorder = Color 46 46 56 255

colorHeading :: Color
colorHeading = Color 129 140 248 255 -- Indigo accent

--------------------------------------------------------------------------------
-- 6. Live Preview Rendering Engine
--------------------------------------------------------------------------------

renderBlock :: Font -> BlockNode -> Float -> Float -> Float -> IO Float
renderBlock font block x y w = case block of
  BlockSeq bs ->
    foldM (\currY b -> renderBlock font b x currY w) y bs

  Paragraph inline -> do
    let wordsList = fragmentToWords =<< toFragments inline
    nextY <- layoutWords font wordsList x y w 18.0 24.0 False
    return (nextY + 8.0)

  Plain inline -> do
    let wordsList = fragmentToWords =<< toFragments inline
    nextY <- layoutWords font wordsList x y w 18.0 24.0 False
    return (nextY + 4.0)

  ThematicBreak -> do
    let lineY = y + 8.0
    drawRectangle (round x) (round lineY) (round w) 1 colorBorder
    return (y + 20.0)

  BlockQuote inner -> do
    nextY <- renderBlock font inner (x + 24.0) y (w - 24.0)
    let barColor = Color 139 92 246 255 -- Indigo violet border
    drawRectangle (round x + 6) (round y) 4 (round (nextY - y - 8.0)) barColor
    return nextY

  CodeBlock _ code -> do
    let codeLines = lines (T.unpack code)
        lineH = 22.0
        padding = 12.0
        blockH = padding * 2.0 + fromIntegral (length codeLines) * lineH
    drawRectangle (round x) (round y) (round w) (round blockH) colorCodeBg
    foldM_ (\currY codeLine -> do
      drawTextEx font codeLine (Vector2 (x + padding) currY) 16.0 1.0 colorCodeText
      return (currY + lineH)
      ) (y + padding) codeLines
    return (y + blockH + 16.0)

  Heading level inline -> do
    let fontSize = case level of
          1 -> 26.0
          2 -> 22.0
          _ -> 18.0
        lineH = fontSize + 6.0
        wordsList = fragmentToWords =<< toFragments inline
    let startX = if level == 1 then x + 8.0 else x
        rectW = if level == 1 then w - 8.0 else w
    when (level == 1) $
      drawRectangle (round x) (round y) 4 (round lineH) colorHeading
    nextY <- layoutWords font wordsList startX y rectW fontSize lineH True
    return (nextY + 12.0)

  List listType _ items -> do
    (finalY, _) <- foldM (\(currY, idx) item -> do
      let bulletStr = case listType of
            BulletList _ -> "•"
            OrderedList start _ _ -> show (start + idx - 1) ++ "."
      drawTextEx font bulletStr (Vector2 x currY) 18.0 1.0 colorHeading
      nextY <- renderBlock font item (x + 24.0) currY (w - 24.0)
      return (nextY + 8.0, idx + 1)
      ) (y, 1) items
    return finalY

  RawBlock _ _ -> return y
  ReferenceLinkDefinition _ _ -> return y

--------------------------------------------------------------------------------
-- 7. Main Loop & Event Processing
--------------------------------------------------------------------------------

getChars :: IO [Char]
getChars = do
  c <- getCharPressed
  if c == 0
    then return []
    else do
      rest <- getChars
      return (chr c : rest)

getKeys :: IO [KeyboardKey]
getKeys = do
  k <- getKeyPressed
  if k == KeyNull
    then return []
    else do
      rest <- getKeys
      return (k : rest)

runEditor :: IO ()
runEditor = do
  setConfigFlags [WindowResizable]
  let initWidth = 1200
  let initHeight = 800
  resources <- initWindow initWidth initHeight "Premium Markdown Editor"
  
  font <- getFontDefault
  
  let loop state = do
        shouldQuit <- windowShouldClose
        if shouldQuit
          then return ()
          else do
            w <- getScreenWidth
            h <- getScreenHeight
            
            -- Read typed inputs
            chars <- getChars
            let stateAfterChars = foldl (flip handleChar) state chars
            
            -- Read action keys
            keys <- getKeys
            let stateAfterKeys = foldl (flip handleKey) stateAfterChars keys
            
            -- Check for repeat/held keys manually if necessary, or rely on getKeyPressed queue
            -- (Backspaces, Delete, Arrows repeat in raylib via getKeyPressed automatically)
            
            -- Handle scrolling
            wheel <- getMouseWheelMove
            mouseX <- getMouseX
            let isMouseInEditor = mouseX < w `div` 2
            let nextState = if isMouseInEditor
                  then stateAfterKeys { scrollYEditor = max 0.0 (scrollYEditor stateAfterKeys - wheel * 30.0) }
                  else stateAfterKeys { scrollYPreview = max 0.0 (scrollYPreview stateAfterKeys - wheel * 30.0) }
            
            -- Keep cursor in editor viewport (Auto Scroll)
            let currCursorRow = cursorRow nextState
            let lineH = 22.0
            let editorViewH = fromIntegral h - 50.0
            let cursorYInEditor = currCursorRow * round lineH
            let margin = 40.0
            
            let finalState =
                  let scrollE = scrollYEditor nextState
                      cursorMinY = scrollE + margin
                      cursorMaxY = scrollE + editorViewH - margin - lineH
                      newScroll
                        | fromIntegral cursorYInEditor < cursorMinY =
                            max 0.0 (fromIntegral cursorYInEditor - margin)
                        | fromIntegral cursorYInEditor > cursorMaxY =
                            max 0.0 (fromIntegral cursorYInEditor - editorViewH + margin + lineH)
                        | otherwise = scrollE
                  in nextState { scrollYEditor = newScroll }
            
            -- Render
            beginDrawing
            clearBackground colorBg
            
            -- Draw sleek top bar
            drawRectangle 0 0 w 50 colorHeaderBg
            drawTextEx font "MD PRO EDITOR" (Vector2 20.0 14.0) 22.0 1.0 colorHeading
            
            let totalLines = length (editorLines finalState)
                totalWords = length (words (unlines (editorLines finalState)))
                statusText = "Lines: " ++ show totalLines ++ "  |  Words: " ++ show totalWords ++ "  |  Live Sync Active"
            statusSz <- measureTextEx font statusText 16.0 1.0
            let (Vector2 statusW _) = statusSz
            drawTextEx font statusText (Vector2 (fromIntegral w - statusW - 20.0) 17.0) 16.0 1.0 colorTextNormal
            drawLine 0 50 w 50 colorBorder
            
            -- Compute dimensions
            let midX = w `div` 2
                paneH = h - 50
            
            --------------------------------------------------------------------
            -- Left Pane: Syntax Highlighted Editor
            --------------------------------------------------------------------
            beginScissorMode 0 50 midX paneH
            drawRectangle 0 50 midX paneH colorEditorBg
            
            -- Draw editor lines
            let startY = 50.0 - scrollYEditor finalState
            foldM_ (\currY (lineIdx, lineText) -> do
              -- Draw line number
              let numStr = show (lineIdx + 1)
              numSz <- measureTextEx font numStr 14.0 1.0
              let (Vector2 numW _) = numSz
              drawTextEx font numStr (Vector2 (35.0 - numW) (currY + 3.0)) 14.0 1.0 (Color 100 116 139 255)
              
              -- Draw line highlighted tokens
              let tokens = highlightLine lineText
              foldM_ (\curX HighlightedToken{..} -> do
                drawTextEx font tokText (Vector2 curX currY) 18.0 1.0 tokColor
                sz <- measureTextEx font tokText 18.0 1.0
                let (Vector2 sx _) = sz
                return (curX + sx)
                ) 50.0 tokens
              
              return (currY + lineH)
              ) startY (zip [0..] (editorLines finalState))
            
            -- Draw blinking cursor
            time <- getTime
            let blinkOn = (floor (time * 2.0) :: Int) `mod` 2 == 0
            when (blinkOn && cursorRow finalState < length (editorLines finalState)) $ do
              let cursorL = editorLines finalState !! cursorRow finalState
                  cursorPrefix = take (cursorCol finalState) cursorL
              prefixSz <- measureTextEx font cursorPrefix 18.0 1.0
              let (Vector2 px _) = prefixSz
                  cursorX = 50.0 + px
                  cursorY = startY + fromIntegral (cursorRow finalState) * lineH + 2.0
              drawRectangle (round cursorX) (round cursorY) 2 (round lineH - 4) colorTextBold
            
            endScissorMode
            
            -- Divider
            drawLine midX 50 midX h colorBorder
            
            --------------------------------------------------------------------
            -- Right Pane: Rendered Live Preview
            --------------------------------------------------------------------
            beginScissorMode midX 50 (w - midX) paneH
            drawRectangle midX 50 (w - midX) paneH colorPreviewBg
            
            -- Compile and render Markdown
            let mdSrc = unlines (editorLines finalState)
            let mdAst = parseMarkdown mdSrc
            let previewY = 70.0 - scrollYPreview finalState
            let previewW = fromIntegral (w - midX) - 40.0
            
            case mdAst of
              Left _ -> do
                drawTextEx font "Parsing Markdown..." (Vector2 (fromIntegral midX + 20.0) 70.0) 18.0 1.0 colorTextNormal
              Right ast -> do
                void $ renderBlock font ast (fromIntegral midX + 20.0) previewY previewW
            
            endScissorMode
            
            endDrawing
            loop finalState
  loop initialState
  closeWindow (Just resources)
