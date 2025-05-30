# MyPandoc

A multi-format document converter written in Haskell, inspired by Pandoc. This project allows converting documents between different formats: Markdown, XML, and JSON.


## 📋 Table of Contents

- [Description](#description)
- [Features](#features)
- [Installation](#installation)
- [Usage](#usage)
- [Supported Formats](#supported-formats)
- [Examples](#examples)
- [Architecture](#architecture)
- [Tests](#tests)
- [Development](#development)
- [Error Handling](#error-handling)
- [Test Results](#test-results)
- [Coding Style](#coding-style)
- [License](#license)
- [Authors](#authors)

## 📖 Description

MyPandoc is a document conversion tool that transforms files between different markup formats. It supports reading and writing documents in Markdown, XML, and JSON, while preserving the structure and semantics of the content.

## ✨ Features

- **Multi-format conversion**: Markdown ↔ XML ↔ JSON
- **Automatic input format detection**: Based on file extension
- **Support for basic elements**:
  - Paragraphs and plain text
  - Headers with hierarchical levels
  - Formatting: **bold**, *italic*, <u>underline</u>
  - Bullet lists with levels
  - Code blocks with language
  - Inline code
  - Links and images
  - Quotes
- **Document metadata**: Title, authors, date
- **Flexible output**: To file or stdout

## 🔧 Installation

### Prerequisites

- [Stack](https://docs.haskellstack.org/en/stable/README/) (Haskell build tool)
- GHC (Glasgow Haskell Compiler)

### Compilation

```bash
# Clone the project
git clone <repository-url>
cd mypandoc

# Compile the project
make all
# or directly with stack
stack build --copy-bins
```

The `mypandoc` executable will be generated in the current directory.

## 🚀 Usage

### Basic syntax

```bash
./mypandoc -i <input_file> -f <output_format> [-o <output_file>] [-e <input_format>]
```

### Options

- `-i <file>`: Input file to convert (**required**)
- `-f <format>`: Output format (**required**)
  - `markdown` or `md`: Markdown format
  - `xml`: XML format
  - `json`: JSON format
- `-o <file>`: Output file (optional, prints to stdout if omitted)
- `-e <format>`: Input format (optional, automatically detected from extension)

## 📝 Supported Formats

### Markdown
- Headers (`#`, `##`, `###`, etc.)
- Paragraphs
- **Bold** (`**text**`)
- *Italic* (`*text*`)
- Bullet lists (`-` or `*`)
- Code blocks (` ``` `)
- Inline code (`` `code` ``)
- Links (`[text](url)`)
- Images (`![alt](url)`)

### XML
Hierarchical structure with semantic elements corresponding to Markdown elements.

### JSON
Structured representation of the document AST with all metadata preserved.

## 💡 Examples

### Markdown to XML conversion
```bash
./mypandoc -i document.md -f xml -o document.xml
```

### XML to JSON conversion (to stdout)
```bash
./mypandoc -i document.xml -f json
```

### Conversion with explicit input format
```bash
./mypandoc -i file.txt -e markdown -f json -o output.json
```

### Example files

The `test_files/` directory contains several examples:
- `syntaxe.md`: Complete example with all supported elements
- `simple.xml`: Basic XML document
- `all.md`: Complex document with metadata

## 🏗️ Architecture

The project is organized into Haskell modules:

```
src/
├── Core/
│   ├── Ast.hs          # AST (Abstract Syntax Tree) definition
│   └── Library.hs      # Utility functions and core parser
├── Parser/
│   ├── Parsing.hs      # Main parser
│   ├── Markdown.hs     # Markdown parser
│   ├── XML.hs          # XML parser
│   └── Json.hs         # JSON parser
├── Render/
│   ├── Rendering.hs    # Main renderer
│   ├── Markdown.hs     # Markdown rendering
│   ├── XML.hs          # XML rendering
│   ├── Json.hs         # JSON rendering
│   └── Utils.hs        # Rendering utilities
└── Conf.hs             # Configuration and argument management
```

### AST (Abstract Syntax Tree)

The project uses a unified AST to represent all documents:

```haskell
data Document = Document Header [Block]
data Header = Header { title :: [Inline], authors :: Maybe [Inline], date :: Maybe String }
data Block = Para [Inline] | Section Int (Maybe [Inline]) [Block] | CodeBlock String String | BulletList Int [[Block]]
data Inline = Str String | Bold [Inline] | Italic [Inline] | Underline [Inline] | CodeInline String | Link [Inline] String | Image [Inline] String | Quote [Inline]
```

## 🧪 Tests

```bash
# Run unit tests
make tests_run

# or directly with stack
stack test
```

The project includes tests to verify:
- Correct parsing of each format
- Faithful conversion between formats
- Error handling

## 🛠️ Development

### Development compilation
```bash
stack build
```

### Cleanup
```bash
make clean      # Clean temporary files
make fclean     # Clean everything and remove executable
make re         # Clean and recompile
```

### Make command structure

- `make all`: Compile the project
- `make clean`: Clean temporary files
- `make fclean`: Remove all generated files
- `make tests_run`: Run tests
- `make re`: Clean and recompile

## 🐛 Error Handling

The program returns the following error codes:
- `0`: Success
- `84`: Argument error, file not found, or parsing error

Common errors:
- Missing or invalid arguments
- Input file not found
- Unsupported format
- Source document parsing error

## 📊 Test Results

| Test Category | Score | Percentage |
|---------------|-------|------------|
| Basic Document | 6/6 | 100% |
| Hard Test | 2/4 | 50% |
| Json → Document → Markdown | 12/12 | 100% |
| Markdown → Document → Json | 12/12 | 100% |
| Options | 5/5 | 100% |
| Robustness | 9/9 | 100% |
| Simple Document | 6/6 | 100% |
| Xml → Document → Markdown | 12/12 | 100% |
| **Total** | **64/66** | **97%** |

### 🎨 Coding Style
- **0 coding style errors** - All source code follows Epitech C Coding Style guidelines

## 📄 License

This project is licensed under the GNU Public License version 3.0 - see the LICENSE file for details.

## 👥 Authors

- [@WilliamJlvt](https://github.com/WilliamJlvt)
- [@Nerzouille](https://github.com/Nerzouille)
- [@FLOW](https://github.com/FLOWleplusbeau)
- [@ramosleandre](https://github.com/ramosleandre)

EPITECH Project 2025 - B-FUN-400-LYN-4-1-mypandoc
