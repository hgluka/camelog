# camelog

A static blog generator written in OCaml.

## Dependencies

To run camelog, `libonig5` is required for syntax highlighting and `pandoc`, `LaTeX` and `dvisvgm` are optional dependencies for math and  TikZ figure rendering.

## Usage

```
camelog INPUT_DIR OUTPUT_DIR [-verbose]
```

camelog renders each `.md` file into `OUTPUT_DIR` as `.html` and copies every other file as is.

Files and folders whose names start with `_` are never rendered or copied: 

```
source/
  _template.html          template for pages in this folder
  _grammars/racket.json   extra highlighting grammars
  _drafts/new-post.md     unfinished posts
  index.md
  posts/
    _template.html
    2020-03-31-island-generation-with-typed-racket.md
  styles/styles.css
```

## Templates

Every folder with markdown files needs a `_template.html`. A template is an HTML file with three placeholders:

- `inscribe:title` is the page title.
- `inscribe:content` is the rendered markdown.
- `inscribe:posts` is a list of links to all posts, newest first.

```html
<title>inscribe:title</title>
<div id="page_content">inscribe:content</div>
```

## Posts

Posts are markdown files under `INPUT_DIR/posts/`. If the file names contain dates like `YYYY-MM-DD-some-title.md`, camelog sorts the post list by that date and shows it next to the title.

A page's title comes from its first line starting with `##`, without the `#`s. Without one, the file name is the title.

Markdown is rendered with [cmarkit](https://erratique.ch/software/cmarkit). Raw HTML passes through.

## Links

Plain links are left as written. To have camelog find a file and write the right relative path, start the link with `seek:`:

- `seek:/styles/styles.css` is an exact path from `INPUT_DIR`.
- `seek:styles.css` is a file name. It must match exactly one file in the site.

Markdown files are linked by their source name, so `seek:2020-03-31-island-generation-with-typed-racket.md` links to the generated `.html`. `seek:` works in templates and in markdown, in `href` and `src` attributes, markdown links and images:

```html
<link rel="stylesheet" href="seek:styles.css">
<a href="seek:/index.md">home</a>
```

```markdown
See [the previous post](seek:2020-03-29-prijavite-se-za-plmw.md).
![screenshot](seek:procsland_screenshot.png)
```

The build stops with an error if a `seek:` link matches no file, matches more than one file, or if it contains a `/` without starting with one.

## Code highlighting

Code blocks are highlighted at build time with [hilite](https://github.com/patricoferris/hilite) and TextMate grammars, the format VS Code uses.

hilite includes grammars for OCaml, dune, opam, shell and diff. For other languages, put TextMate grammar `.json` files in `INPUT_DIR/_grammars/`. [Shiki's grammar collection](https://github.com/shikijs/textmate-grammars-themes/tree/main/packages/tm-grammars) is a good source.

A block's language is matched against each grammar's `name` or `fileTypes`, so ```` ```racket ```` and ```` ```rkt ```` can both find a Racket grammar.

## Math

`$...$` (inline), `$$...$$` (display) and ```` ```math ```` blocks are converted to MathML at build time by [pandoc](https://pandoc.org), which must be on `PATH` for sites that use math.

## TikZ figures

```` ```tikz ```` blocks are compiled with `latex` and `dvisvgm` at build time and inlined as SVG. The block holds the picture itself, for example a `tikzpicture` or a `tikz-cd` diagram:

````markdown
```tikz
\begin{tikzcd}
A \arrow[r, "f"] \arrow[d, "g"'] & B \arrow[d, "h"] \\
C \arrow[r, "k"'] & D
\end{tikzcd}
```
````

Each figure is wrapped in a document that loads `tikz`, `tikz-cd` and the `arrows.meta`, `positioning` and `automata` libraries. Put your own preamble in `INPUT_DIR/_tikz.tex` to replace it. It should select pgf's dvisvgm driver before loading TikZ, as the default does:

```latex
\documentclass{article}
\pagestyle{empty}
\def\pgfsysdriver{pgfsys-dvisvgm.def}
\usepackage{tikz}
```

dvisvgm crops each figure to what it draws, so the page layout doesn't matter.

Black is drawn as `currentColor`, so figures take the colour of the surrounding text. Each SVG sits in a `<div class="tikz">` for styling. A figure that doesn't compile stops the build with LaTeX's error lines. Sites without TikZ blocks don't need TeX at all.

With TeX Live, the needed packages are `scheme-basic pgf tikz-cd dvisvgm`. On Debian and Ubuntu, they are `texlive-latex-base texlive-pictures dvisvgm`.

## Building

camelog needs the Oniguruma C library and its headers (`oniguruma-devel` on Void, `libonig-dev` on Debian and Ubuntu).

```
dune build
dune runtest
```

`test/golden.t` builds `test/test_website` and compares the output. After an intended change to the output, check the diff from `dune runtest` and accept it with `dune promote`.
