<div align="center">

# MyPandoc
### Epitech - Functional Programming | Year 2

![Language](https://img.shields.io/badge/language-Haskell-blue?style=for-the-badge)
![Year](https://img.shields.io/badge/year-2025-lightgrey?style=for-the-badge)
![Grade](https://img.shields.io/badge/grade-64%2F66_tests-brightgreen?style=for-the-badge)

</div>

Multi-format document converter in Haskell, inspired by Pandoc. Reads documents in Markdown, XML, or JSON, parses them into a shared AST, then renders back out to any of the three formats. The project is built entirely on a hand-rolled parser combinator library with no external parsing dependencies.

## How it works

```
src/
  Core/
    Ast.hs          Document/Header/Block/Inline ADT — the shared IR
    Library.hs      Parser combinator library (Parser newtype, atoms, combinators)
  Parser/
    Parsing.hs      top-level dispatch: picks the right parser from FileType
    Markdown.hs     Markdown -> Document
    XML.hs          XML -> Document
    Json.hs         JSON -> Document
  Render/
    Rendering.hs    renderDocument dispatch
    Markdown.hs     Document -> Markdown
    XML.hs          Document -> XML
    Json.hs         Document -> JSON
    Utils.hs        shared rendering helpers
  Conf.hs           CLI flag parsing and validation
app/
  Main.hs           entry point
```

Every format round-trips through the same `Document` type: a `Header` (title, optional authors, optional date) and a list of `Block`s (paragraphs, sections, code blocks, bullet lists). Inline content is a recursive ADT covering bold, italic, underline, inline code, links, images, and quotes.

`Main` reads the file, dispatches to `parserDocument iformat`, and on success calls `renderDocument doc oformat`. If `-e` isn't given, the input format is inferred from the file extension.

## Build & Run

```bash
make
./mypandoc -i <file> -f <format> [-o <outfile>] [-e <informat>]
```

```bash
./mypandoc -i doc.md -f xml
./mypandoc -i doc.xml -f json -o out.json
./mypandoc -i file.txt -e markdown -f json
```

Supported format values: `markdown` / `md`, `xml`, `json`. Exit code 84 on any argument, file, or parse error.

## A few things worth noting

`Core.Library` is a full parser combinator library written from scratch: `Parser` is a newtype over `String -> Maybe (a, String)`, with `Functor`, `Applicative`, `Alternative`, and `Monad` instances. This gives the parsers clean do-notation and `<|>` choice without depending on Parsec or Megaparsec.

The XML parser handles attributes via a small `attr` combinator that parses `key="value"` pairs with `sepBy`, and `betweenTags` scopes any sub-parser to the content between open/close tags. `openTag` returns the attribute list so parsers can inspect them without a second pass.

The input format auto-detection in `Conf` just does `reverse . takeWhile (/= '.') . reverse` on the filename — no library needed. If `-e` is provided it takes priority, which handles cases like `.txt` files that contain Markdown.

---

Built as part of my Epitech curriculum (Promo 2028, Lyon).
Group project with William Jolivet, Noa Smoter, and Leandre Ramos.
Check the rest of my projects at [github.com/FLOWleplusbeau](https://github.com/FLOWleplusbeau).
