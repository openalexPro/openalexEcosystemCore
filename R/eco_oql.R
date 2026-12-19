#' Format an OQL query for reading
#'
#' Lays out an OQL query (<https://help.openalex.org/access/oql/>) so that people
#' can read and review it, and gives each part a role that a renderer turns into
#' plain text, styled Markdown for pandoc (Word) or HTML. Only the layout and the
#' case of the operators change: the formatted query means the same as the
#' original.
#'
#' @details
#' **Input.** The OQL that OpenAlex returns (`get works where <condition>`, then
#' one `and <condition>` line per further condition, long lists broken over
#' several lines), or the flat form: `get works from <years>`, then one `where`
#' or `and` line per condition. A condition is `<field> has (...)`,
#' `<field> has not (...)`, `<field> is (...)` or any other text. Empty lines and
#' lines starting with `#` (notes) are dropped. Lines inside an open bracket are
#' joined to the line that opened it.
#'
#' **Layout rules.**
#' 1. The first line, up to `where`, is a line of its own (`get works`,
#'    `get works from 2019-2027`, `works (all corpora)`).
#' 2. One condition per line, as in the input, starting with `where` or `AND`.
#' 3. A `has (...)` or `has not (...)` list with two or more terms is broken up:
#'    - the line ends with the opening bracket: `<joiner> <field> <verb> (`;
#'    - the first term on the next line, indented by 6 spaces;
#'    - every further term on its own line, indented by 2 spaces, then `OR`, then
#'      2 spaces, so that the terms line up under the first one;
#'    - the closing bracket `)` alone on the last line, not indented.
#' 4. The list is split only at an `OR` outside quotes and inner brackets: an
#'    inner group such as `(behaviour OR behavior)` stays on one line, as one
#'    term, and an `OR` inside a quoted phrase (`"a or b"`) is part of the phrase.
#' 5. An `is (...)` list (`type`, `domain`, `DOI`, ...) stays on one line unless
#'    that line is longer than `width`; then it is broken up as in rule 3. A
#'    `has (...)` list with one term stays on one line.
#'
#' **Case.** `or` outside quotes and the `and` that joins conditions are written
#' in capitals (`OR`, `AND`); OQL reads them alike, so this changes nothing.
#' An `and` inside a list keeps its case: OQL's proximity form
#' (`climate and change within 5 words of each other`) fails with `AND`.
#' Everything else keeps its case.
#'
#' **Roles** (`render$style(text, role)` is called once per part):
#'
#' | Role | Parts | Word style ([eco_oql_docx_styles()] defaults) |
#' |---|---|---|
#' | `keyword` | `get works`, `from`, `where`, the brackets of a condition | bold, blue `1F4E79` |
#' | `operator` | `AND`/`and`, `OR`, `NOT` | bold, orange `C55A11` |
#' | `field` | `title-abstract-keywords`, `type`, `full text`, ... | green `2E7D32` |
#' | `verb` | `has`, `has not`, `is` | bold, purple `7030A0` |
#' | `modifier` | `stemmed` (outside quotes) | italic, grey `7F7F7F` |
#' | `term` | search terms, quoted phrases, values, inner brackets, spaces | plain |
#'
#' The brackets of an inner group are part of the term, not keywords.
#'
#' **Renderer.** A list of three functions: `style(text, role)` returns the text
#' of one part (escaped for the output format), `indent(n)` returns n spaces of
#' indentation, `wrap(lines)` wraps the finished lines (e.g. in a `<pre>` block).
#'
#' @param oql The query: one string (with line breaks) or one string per line.
#' @param render A renderer: [eco_oql_render_text()] (default),
#'   [eco_oql_render_pandoc()] or [eco_oql_render_html()], or a list of the same
#'   three functions.
#' @param width Longest line, in characters, for an `is (...)` list on one line.
#' @return A character vector, one element per output line, as wrapped by the
#'   renderer.
#' @seealso [eco_oql_docx_styles()] for the Word styles used by
#'   [eco_oql_render_pandoc()].
#' @examples
#' q <- c(
#'   "get works from 2019-2027",
#'   'where title-abstract-keywords has (value* or (behaviour OR behavior) OR "a or b")',
#'   "and type is (article or review)"
#' )
#' cat(eco_oql_format(q), sep = "\n")
#' # get works from 2019-2027
#' # where title-abstract-keywords has (
#' #       value*
#' #   OR  (behaviour OR behavior)
#' #   OR  "a or b"
#' # )
#' # AND type is (article OR review)
#' cat(eco_oql_format(q, eco_oql_render_html()), sep = "\n")
#'
#' # as OpenAlex returns it
#' cat(
#'   eco_oql_format(
#'     "get works where full text has (coral or reef)\n  and published in 2020"
#'   ),
#'   sep = "\n"
#' )
#' @export
eco_oql_format <- function(oql, render = eco_oql_render_text(), width = 80L) {
  s <- render$style
  lines <- trimws(unlist(strsplit(oql, "\n", fixed = TRUE)))
  lines <- lines[nzchar(lines) & !startsWith(lines, "#")]

  # join the lines of a bracket that spans several lines
  joined <- character()
  buf <- ""
  for (l in lines) {
    buf <- if (!nzchar(buf)) {
      l
    } else if (endsWith(buf, "(") || startsWith(l, ")")) {
      paste0(buf, l)
    } else {
      paste(buf, l)
    }
    if (attr(.oql_mask(buf), "depth") <= 0L) {
      joined <- c(joined, buf)
      buf <- ""
    }
  }
  if (nzchar(buf)) {
    joined <- c(joined, buf)
  }
  if (!length(joined)) {
    return(render$wrap(character()))
  }

  # the first line up to "where" is the head line
  head <- NULL
  if (!grepl("^(where|and)\\b", joined[1], ignore.case = TRUE, perl = TRUE)) {
    m <- regexpr(
      "\\s+where\\b",
      .oql_mask(joined[1]),
      ignore.case = TRUE,
      perl = TRUE
    )
    if (m > 0) {
      head <- substr(joined[1], 1, m - 1)
      joined[1] <- trimws(substring(joined[1], m))
    } else if (grepl("^get\\b", joined[1], ignore.case = TRUE, perl = TRUE)) {
      head <- joined[1]
      joined <- joined[-1]
    }
  }

  # search terms, quoted strings and the spaces/brackets between them
  term <- function(t) {
    tok <- regmatches(
      t,
      gregexpr('"[^"]*"|"|[^"\\s()]+|[\\s()]+', t, perl = TRUE)
    )[[1]]
    paste(
      vapply(
        tok,
        function(x) {
          if (toupper(x) == "OR") {
            s("OR", "operator")
          } else if (toupper(x) == "AND" || x == "NOT") {
            # "and" keeps its case: proximity needs it ("a and b within 3 words")
            s(x, "operator")
          } else if (x == "stemmed") {
            s(x, "modifier")
          } else {
            s(x, "term")
          }
        },
        ""
      ),
      collapse = ""
    )
  }

  condition <- function(l) {
    kw <- regmatches(
      l,
      regexpr("^(where|and)\\b", l, ignore.case = TRUE, perl = TRUE)
    )
    lead <- if (!length(kw)) {
      NULL
    } else if (tolower(kw) == "and") {
      s("AND", "operator")
    } else {
      s(kw, "keyword")
    }
    rest <- trimws(if (length(kw)) substring(l, nchar(kw) + 1) else l)
    # field, verb and value, matched outside quotes and brackets
    m <- regexec(
      "^(.+?) (has not|has|is) (.+)$",
      .oql_mask(rest),
      ignore.case = TRUE,
      perl = TRUE
    )[[1]]
    if (m[1] == -1) {
      return(paste(c(lead, term(rest)), collapse = " "))
    }
    part <- substring(rest, m[-1], m[-1] + attr(m, "match.length")[-1] - 1)
    verb <- part[2]
    value <- part[3]
    lead <- paste(c(lead, s(part[1], "field"), s(verb, "verb")), collapse = " ")
    if (!startsWith(value, "(") || grepl("[^_]", .oql_mask(value))) {
      return(paste(lead, term(value)))
    }
    inner <- trimws(substr(value, 2, nchar(value) - 1))
    terms <- .oql_split(inner, "\\s+OR\\s+")
    one <- length(terms) < 2 ||
      (tolower(verb) == "is" && nchar(l) <= width)
    if (one) {
      return(paste0(
        lead,
        " ",
        s("(", "keyword"),
        term(inner),
        s(")", "keyword")
      ))
    }
    c(
      paste(lead, s("(", "keyword")),
      paste0(render$indent(6), term(terms[1])),
      paste0(
        render$indent(2),
        s("OR", "operator"),
        render$indent(2),
        vapply(terms[-1], term, "", USE.NAMES = FALSE)
      ),
      s(")", "keyword")
    )
  }

  out <- unlist(lapply(joined, condition))
  if (!is.null(head)) {
    hm <- regmatches(
      head,
      regexec("^(.*\\bfrom)\\s+(.+)$", head, perl = TRUE)
    )[[1]]
    head <- if (length(hm)) {
      paste(s(hm[2], "keyword"), term(hm[3]))
    } else {
      s(head, "keyword")
    }
    out <- c(head, out)
  }
  render$wrap(out)
}

#' Hide quoted strings and bracket contents
#'
#' Replaces every character inside double quotes or brackets (the quotes and
#' brackets included) by `_`, so that a regular expression on the result only
#' finds text at the top level; positions are those of `x`.
#' @param x One string.
#' @return The masked string, with attribute `depth` (open brackets at the end).
#' @keywords internal
#' @noRd
.oql_mask <- function(x) {
  ch <- strsplit(x, "")[[1]]
  depth <- 0L
  inq <- FALSE
  for (i in seq_along(ch)) {
    hide <- inq || depth > 0L
    if (ch[i] == "\"") {
      inq <- !inq
      hide <- TRUE
    } else if (!inq && ch[i] == "(") {
      depth <- depth + 1L
      hide <- TRUE
    } else if (!inq && ch[i] == ")") {
      depth <- depth - 1L
      hide <- TRUE
    }
    if (hide) {
      ch[i] <- "_"
    }
  }
  structure(paste(ch, collapse = ""), depth = depth)
}

#' Split at a separator outside quotes and brackets
#' @param x One string.
#' @param sep Regular expression (perl, case ignored).
#' @return The parts, trimmed.
#' @keywords internal
#' @noRd
.oql_split <- function(x, sep) {
  m <- gregexpr(sep, .oql_mask(x), ignore.case = TRUE, perl = TRUE)[[1]]
  if (m[1] == -1) {
    return(x)
  }
  trimws(substring(x, c(1, m + attr(m, "match.length")), c(m - 1, nchar(x))))
}

#' OQL renderer: plain text
#'
#' The layout of [eco_oql_format()] only: no styling, normal spaces for the
#' indentation.
#' @return A renderer (list of `style`, `indent`, `wrap`).
#' @examples
#' eco_oql_format("get works where type is (article or review)", eco_oql_render_text())
#' @export
eco_oql_render_text <- function() {
  list(
    style = function(x, role) x,
    indent = function(n) strrep(" ", n),
    wrap = function(lines) lines
  )
}

#' OQL renderer: Markdown for pandoc (Word)
#'
#' Pandoc Markdown that becomes a styled query in a .docx.
#'
#' @details
#' - The query is a line block (`| ` before each line) inside a div with
#'   paragraph style `OQL` (`::: {custom-style="OQL"}`): a line block keeps the
#'   line breaks and the indentation.
#' - The indentation is non-breaking spaces (U+00A0): pandoc drops leading
#'   normal spaces.
#' - Each part other than a term is a span with character style `OQL <role>`
#'   (`[OR]{custom-style="OQL operator"}`); terms are plain text.
#' - All text is escaped for Markdown (backslash, backtick, `*`, `_`, `<`, `>`,
#'   `#`, `|`, `[`, `]`), so that `MPA*` or `[Social Sciences](2)` are not read
#'   as emphasis or links.
#' - Convert with `pandoc -f markdown-smart --reference-doc <ref.docx>`: without
#'   `-smart` pandoc turns straight quotes into curly ones, which are not valid
#'   OQL. The reference docx must hold the styles: insert
#'   [eco_oql_docx_styles()] into its `word/styles.xml`. A style it does not
#'   hold is created by pandoc without formatting.
#' - Google Docs keeps the look of these styles (as direct formatting) when it
#'   converts the .docx. Text typed there gets curly quotes again: normalise them
#'   (and U+00A0) before reading a query back.
#' @return A renderer (list of `style`, `indent`, `wrap`).
#' @examples
#' cat(
#'   eco_oql_format("get works where title has (MPA* or reserve)", eco_oql_render_pandoc()),
#'   sep = "\n"
#' )
#' @export
eco_oql_render_pandoc <- function() {
  # perl = TRUE: the default engine reads the escaped "]" in the class differently
  esc <- function(x) gsub("([\\\\*_`<>#|\\[\\]])", "\\\\\\1", x, perl = TRUE)
  list(
    style = function(x, role) {
      if (role == "term") {
        esc(x)
      } else {
        sprintf('[%s]{custom-style="OQL %s"}', esc(x), role)
      }
    },
    indent = function(n) strrep("\u00a0", n),
    wrap = function(lines) {
      c('::: {custom-style="OQL"}', paste("|", lines), ":::")
    }
  )
}

#' OQL renderer: HTML
#'
#' A `<pre class="oql">` block; each part other than a term in
#' `<span class="oql-<role>">` (`oql-keyword`, `oql-operator`, `oql-field`,
#' `oql-verb`, `oql-modifier`). Text is escaped with [eco_html_escape()]. Style
#' the classes with CSS, e.g. `.oql-operator {font-weight: bold; color: #C55A11}`
#' (the colours of [eco_oql_docx_styles()]).
#' @return A renderer (list of `style`, `indent`, `wrap`).
#' @examples
#' eco_oql_format("get works where type is (article or review)", eco_oql_render_html())
#' @export
eco_oql_render_html <- function() {
  list(
    style = function(x, role) {
      if (role == "term") {
        eco_html_escape(x)
      } else {
        sprintf('<span class="oql-%s">%s</span>', role, eco_html_escape(x))
      }
    },
    indent = function(n) strrep(" ", n),
    wrap = function(lines) c('<pre class="oql">', lines, "</pre>")
  )
}

#' Word styles for the OQL renderer for pandoc
#'
#' The paragraph style `OQL` and the character styles `OQL <role>` used by
#' [eco_oql_render_pandoc()], as WordprocessingML to insert into the reference
#' docx's `word/styles.xml` before `</w:styles>`.
#'
#' @details
#' - Paragraph style `OQL`: based on Normal, the given font and size, light grey
#'   shading, 3 pt before and 6 pt after the block (`w:before="60"
#'   w:after="120"`, in twentieths of a pt).
#' - Character styles: bold for `keyword`, `operator` and `verb`, italic for
#'   `modifier`, plain for `field`; each in its colour. Style IDs are the names
#'   without the space (`OQLoperator`); pandoc finds a style by its name.
#' - Use fonts Google Docs has (Courier New, Arial) if the document goes there:
#'   it replaces fonts it lacks (pandoc's default Aptos and Consolas) with
#'   unrelated ones.
#'
#' @param colours Named hex colours (without `#`) for the roles `keyword`,
#'   `operator`, `field`, `verb`, `modifier`.
#' @param font Font of the query (monospaced).
#' @param size_pt Font size in points.
#' @param shading Background colour of the block (hex, without `#`).
#' @return One string of XML.
#' @examples
#' # ref.docx unzipped into dir/: add the styles, then zip it again
#' # st <- file.path(dir, "word", "styles.xml")
#' # x <- paste(readLines(st, encoding = "UTF-8"), collapse = "\n")
#' # writeLines(sub("</w:styles>", paste0(eco_oql_docx_styles(), "</w:styles>"), x, fixed = TRUE), st)
#' substr(eco_oql_docx_styles(), 1, 80)
#' @export
eco_oql_docx_styles <- function(
  colours = c(
    keyword = "1F4E79",
    operator = "C55A11",
    field = "2E7D32",
    verb = "7030A0",
    modifier = "7F7F7F"
  ),
  font = "Courier New",
  size_pt = 9,
  shading = "F4F4F4"
) {
  rpr <- c(
    keyword = "<w:b/>",
    operator = "<w:b/>",
    field = "",
    verb = "<w:b/>",
    modifier = "<w:i/>"
  )
  chars <- vapply(
    names(colours),
    function(r) {
      sprintf(
        '<w:style w:type="character" w:customStyle="1" w:styleId="OQL%s"><w:name w:val="OQL %s"/><w:rPr>%s<w:color w:val="%s"/></w:rPr></w:style>',
        r,
        r,
        rpr[[r]],
        colours[[r]]
      )
    },
    ""
  )
  paste0(
    '<w:style w:type="paragraph" w:customStyle="1" w:styleId="OQL"><w:name w:val="OQL"/><w:basedOn w:val="Normal"/>',
    sprintf(
      '<w:pPr><w:shd w:val="clear" w:color="auto" w:fill="%s"/><w:spacing w:before="60" w:after="120"/></w:pPr>',
      shading
    ),
    sprintf(
      '<w:rPr><w:rFonts w:ascii="%s" w:hAnsi="%s"/><w:sz w:val="%d"/></w:rPr></w:style>',
      font,
      font,
      as.integer(round(2 * size_pt))
    ),
    paste(chars, collapse = "")
  )
}
