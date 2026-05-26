# markdown-editor-hs

This project is an implementation of a two-pane Markdown editor in Haskell using
the `h-raylib` graphics engine and the `commonmark` Markdown parsing library.

## Architectural Walkthrough

### 1. The AST and Parser Integration

We defined a custom Markdown AST (`BlockNode` and `InlineNode`) and implemented
instances for `IsBlock`, `IsInline`, `Rangeable`, and `HasAttributes` from
`commonmark`. By doing this, we seamlessly integrated GHC's type-checker with
`commonmark` parsing, letting the library parse a text document directly into
our data structures:

```hs
parseMarkdown :: String -> Either ParseError BlockNode
parseMarkdown content = commonmark "editor_input" (T.pack content)
```

### 2. Editor Core and State transitions

We represented the raw text buffer as a list of lines (`[String]`). All buffer
operations (character insertion, deletion, line splits on enter, tabs, arrow
movements, page jumps, boundary adjustments) are computed using pure
state-transition functions that take `EditorState` and return a new
`EditorState`:

```hs
handleChar :: Char -> EditorState -> EditorState
handleKey :: KeyboardKey -> EditorState -> EditorState
```

This design makes the editor logic extremely easy to reason about and fully
testable in a non-GUI environment.

### 3. Syntax Highlighting

We wrote a robust, pure Haskell Markdown syntax highlighter scanner
(`highlightLine :: String -> [HighlightedToken]`). As the editor draws each
line, it scans and applies custom colors to raw Markdown constructs in real
time:

- `#` Headings (Indigo)
- `**` Bold text (Bright bold white)
- `*` Italic text (Soft emerald green)
- `` ` `` Inline code (Soft rose)
- `>` Blockquotes (Subtle border color)

### 4. Automatic Word Wrapping Engine

For proportional font preview rendering, we wrote a dynamic layout manager that
wraps text on the fly. It flattens `InlineNode` structures into a stream of
style-attributed `LayoutWord`s and spaces. When laying them out on screen, it
measures their dimensions (via `measureTextEx`) and wraps them to the next line
if they exceed the pane's horizontal boundaries.

### 5. Highly Polished Split-Pane UI

Using Raylib's `beginScissorMode` and `endScissorMode`, we isolated the screen
drawing into two independent halves:

- **Left Pane (Editor)**: Line numbers, syntax highlighting, and a blinking
  cursor. If the cursor is moved past the viewport boundary, the editor
  automatically scrolls the viewport to keep the cursor centered.
- **Right Pane (Live Preview)**: Formatted, wrapped text, customized font sizes
  for H1-H3 headings with indigo left-vertical block accents, rounded slate
  backgrounds for code blocks, indented bullet and ordered lists, and
  blockquotes with thick violet left borders.
- Mouse wheel movements scroll each pane independently depending on which pane
  the mouse is hovering over.

## Verification & Test Results

We implemented a test suite in [Spec.hs](./test/Spec.hs) checking **all 12 kinds
of keyboard events** across **20+ distinct boundary conditions**:

1. Character Insertion: advances cursor column and inserts character accurately.
2. Backspace: inside lines, at line starts (verifying merges with previous
   lines), and at document start.
3. Delete: inside lines, at line ends (verifying merges with next lines), and at
   document end.
4. Enter: splitting lines and resetting column cursor indices.
5. Tab: inserting 4 spaces.
6. Left Arrow: standard column decrements, wrapping to previous line ends, and
   document start caps.
7. Right Arrow: standard column increments, wrapping to next line starts, and
   document end caps.
8. Up Arrow: vertical movements and top-line caps.
9. Down Arrow: vertical movements and bottom-line caps.
10. Home / End: jumping to column boundaries.
11. PageUp / PageDown: jumping by 10 rows (capped at boundaries).
