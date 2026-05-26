module Main (main) where

import Lib
import Raylib.Types (KeyboardKey(..))

assertEqual :: (Show a, Eq a) => String -> a -> a -> IO ()
assertEqual desc expected actual = do
  if expected == actual
    then putStrLn $ "  ✓ PASS: " ++ desc
    else do
      putStrLn $ "  ✗ FAIL: " ++ desc
      putStrLn $ "    Expected: " ++ show expected
      putStrLn $ "    Actual:   " ++ show actual
      error "Test suite failed!"

main :: IO ()
main = do
  putStrLn "Starting Markdown Editor Keyboard Event Test Suite..."

  -- Base state for testing
  let baseState = EditorState
        { editorLines = ["Hello", "World", "Haskell"]
        , cursorRow = 1
        , cursorCol = 2 -- cursor is at "Wo|rld"
        , scrollYEditor = 0.0
        , scrollYPreview = 0.0
        }

  -- 1. Test Regular Character Input
  putStrLn "\n1. Testing Regular Character Input..."
  let stateChar = handleChar 'a' baseState
  assertEqual "Insert character 'a' at col 2" ["Hello", "Woarld", "Haskell"] (editorLines stateChar)
  assertEqual "Cursor col advances by 1" 3 (cursorCol stateChar)
  assertEqual "Cursor row remains 1" 1 (cursorRow stateChar)

  -- 2. Test Backspace Event
  putStrLn "\n2. Testing KeyBackspace..."
  -- Backspace at col > 0 ("Wo|rld" -> "W|rld")
  let stateBS = handleKey KeyBackspace baseState
  assertEqual "Backspace inside line removes char before cursor" ["Hello", "Wrld", "Haskell"] (editorLines stateBS)
  assertEqual "Cursor col moves back by 1" 1 (cursorCol stateBS)
  
  -- Backspace at col == 0 ("|World" -> merges with "Hello")
  let stateBS0 = handleKey KeyBackspace baseState { cursorCol = 0 }
  assertEqual "Backspace at start of line merges with previous line" ["HelloWorld", "Haskell"] (editorLines stateBS0)
  assertEqual "Cursor row updates to previous line" 0 (cursorRow stateBS0)
  assertEqual "Cursor col set to end of previous line" 5 (cursorCol stateBS0)

  -- Backspace at start of document (row == 0, col == 0) -> no-op
  let stateBSDocStart = handleKey KeyBackspace baseState { cursorRow = 0, cursorCol = 0 }
  assertEqual "Backspace at start of document is a no-op" ["Hello", "World", "Haskell"] (editorLines stateBSDocStart)
  assertEqual "Cursor remains at (0, 0)" (0, 0) (cursorRow stateBSDocStart, cursorCol stateBSDocStart)

  -- 3. Test Delete Event
  putStrLn "\n3. Testing KeyDelete..."
  -- Delete at col < length ("Wo|rld" -> "Wo|ld")
  let stateDel = handleKey KeyDelete baseState
  assertEqual "Delete inside line removes char at cursor" ["Hello", "Wold", "Haskell"] (editorLines stateDel)
  assertEqual "Cursor remains at same position" (1, 2) (cursorRow stateDel, cursorCol stateDel)

  -- Delete at end of line ("World|" -> merges with "Haskell")
  let stateDelEnd = handleKey KeyDelete baseState { cursorCol = 5 }
  assertEqual "Delete at end of line merges next line" ["Hello", "WorldHaskell"] (editorLines stateDelEnd)
  assertEqual "Cursor remains at same position" (1, 5) (cursorRow stateDelEnd, cursorCol stateDelEnd)

  -- Delete at end of document -> no-op
  let stateDelDocEnd = handleKey KeyDelete baseState { cursorRow = 2, cursorCol = 7 }
  assertEqual "Delete at end of document is a no-op" ["Hello", "World", "Haskell"] (editorLines stateDelDocEnd)

  -- 4. Test Enter Event
  putStrLn "\n4. Testing KeyEnter..."
  let stateEnter = handleKey KeyEnter baseState
  assertEqual "Enter splits line at cursor" ["Hello", "Wo", "rld", "Haskell"] (editorLines stateEnter)
  assertEqual "Cursor row increments to new line" 2 (cursorRow stateEnter)
  assertEqual "Cursor col resets to 0" 0 (cursorCol stateEnter)

  -- 5. Test Tab Event
  putStrLn "\n5. Testing KeyTab..."
  let stateTab = handleKey KeyTab baseState
  assertEqual "Tab inserts 4 spaces" ["Hello", "Wo    rld", "Haskell"] (editorLines stateTab)
  assertEqual "Cursor col advances by 4" 6 (cursorCol stateTab)

  -- 6. Test Navigation Keys
  putStrLn "\n6. Testing Navigation Keys (Arrows, Home, End, PageUp, PageDown)..."
  
  -- Left Arrow
  let stateLeft = handleKey KeyLeft baseState
  assertEqual "Left arrow moves cursor col left" (1, 1) (cursorRow stateLeft, cursorCol stateLeft)
  let stateLeftWrap = handleKey KeyLeft baseState { cursorCol = 0 }
  assertEqual "Left arrow at col 0 wraps to end of previous line" (0, 5) (cursorRow stateLeftWrap, cursorCol stateLeftWrap)
  let stateLeftDocStart = handleKey KeyLeft baseState { cursorRow = 0, cursorCol = 0 }
  assertEqual "Left arrow at start of document is a no-op" (0, 0) (cursorRow stateLeftDocStart, cursorCol stateLeftDocStart)

  -- Right Arrow
  let stateRight = handleKey KeyRight baseState
  assertEqual "Right arrow moves cursor col right" (1, 3) (cursorRow stateRight, cursorCol stateRight)
  let stateRightWrap = handleKey KeyRight baseState { cursorCol = 5 }
  assertEqual "Right arrow at end of line wraps to start of next line" (2, 0) (cursorRow stateRightWrap, cursorCol stateRightWrap)
  let stateRightDocEnd = handleKey KeyRight baseState { cursorRow = 2, cursorCol = 7 }
  assertEqual "Right arrow at end of document is a no-op" (2, 7) (cursorRow stateRightDocEnd, cursorCol stateRightDocEnd)

  -- Up Arrow
  let stateUp = handleKey KeyUp baseState
  assertEqual "Up arrow moves cursor row up" (0, 2) (cursorRow stateUp, cursorCol stateUp)
  let stateUpMuted = handleKey KeyUp baseState { cursorRow = 0 }
  assertEqual "Up arrow at row 0 is a no-op" (0, 2) (cursorRow stateUpMuted, cursorCol stateUpMuted)
  
  -- Down Arrow
  let stateDown = handleKey KeyDown baseState
  assertEqual "Down arrow moves cursor row down" (2, 2) (cursorRow stateDown, cursorCol stateDown)
  let stateDownMuted = handleKey KeyDown baseState { cursorRow = 2 }
  assertEqual "Down arrow at last row is a no-op" (2, 2) (cursorRow stateDownMuted, cursorCol stateDownMuted)

  -- Home Key
  let stateHome = handleKey KeyHome baseState
  assertEqual "Home moves cursor to start of line" 0 (cursorCol stateHome)

  -- End Key
  let stateEnd = handleKey KeyEnd baseState
  assertEqual "End moves cursor to end of line" 5 (cursorCol stateEnd)

  -- PageUp
  let statePageUp = handleKey KeyPageUp baseState { cursorRow = 2 }
  assertEqual "PageUp moves cursor row up by 10 (capped at 0)" 0 (cursorRow statePageUp)

  -- PageDown
  let statePageDown = handleKey KeyPageDown baseState
  assertEqual "PageDown moves cursor row down by 10 (capped at length-1)" 2 (cursorRow statePageDown)

  putStrLn "\nAll 20+ keyboard event test assertions completed successfully!"
