# Porting lexbor to Jolt

buzz-parse implements HTML parsing in Clojure on Jolt, ported from
[lexbor](https://github.com/lexbor/lexbor) (Apache 2.0, the same licence as this
project). The port follows lexbor's structure closely enough that a reader can
go from a lexbor function to its Clojure counterpart and back; this file is the
map, and the rules the port follows.

## Layout

| lexbor                              | buzz-parse                                  |
|-------------------------------------|---------------------------------------------|
| `core/`, `dom/interfaces/*`          | `buzz-parse.dom`                            |
| `tag/`, `html/tag_res.h`             | `buzz-parse.html.tag`, `buzz-parse.html.tags` (generated) |
| `html/token.h`, `token_attr.h`       | `buzz-parse.html.token`                     |
| `html/tokenizer.h`, `.c`, `tokenizer/state.h` | `buzz-parse.html.tokenizer.base`   |
| `html/tokenizer/state.c`             | `buzz-parse.html.tokenizer`                 |
| `html/tokenizer/state_comment.c`     | `buzz-parse.html.tokenizer.comment`         |
| `html/tokenizer/state_doctype.c`     | `buzz-parse.html.tokenizer.doctype`         |
| `html/tokenizer/state_rawtext.c`, `state_rcdata.c` | `buzz-parse.html.tokenizer.rawtext`, `.rcdata` |
| `html/tokenizer/state_script.c`      | `buzz-parse.html.tokenizer.script`          |
| `html/tree.c`, `tree/open_elements.c`, `tree/active_formatting.c` | `buzz-parse.html.tree` |
| `html/tree/insertion_mode/*.c`       | `buzz-parse.html.tree.insertion-mode.*`     |
| `html/parser.c`                      | `buzz-parse.html.parser`                    |
| `html/serialize.c`, `serialize_ext.c`| `buzz-parse.html.serialize`                 |
| `css/syntax/*`                       | `buzz-parse.css.syntax`                     |
| `css/selectors/*`, `selectors/selectors.c` | `buzz-parse.css.selectors`            |
| `html/interfaces/select_element.c`, `option_element.c`, `selectedcontent_element.c` | `buzz-parse.html.select` |

Data tables (tag categories, SVG name fixes, attribute adjustments, character
references) are copied by `dev/generate.clj` from lexbor's generated headers:

    jolt dev/generate.clj /path/to/lexbor

## The tokenizer

A state is a fn of `[tokenizer pos]` answering the position to resume from; it
records the next state with `base/go!`, naming a `base/defstate` by keyword.
States live in several namespaces and refer to each other both ways, so they
never require each other: `defstate` registers each one and `go!` looks it up.
`tokenizer/run!` drives them over the whole string, then once more with
`is-eof` set and every read past the end answering NUL, exactly as lexbor's
fake EOF buffer does, and finally hands the callback an `:eof` token.

A token's text begins as a range of the input: `[begin, pos)` is the run not
yet copied out. The first change in a run (a character reference, CR turned
into LF, NUL replaced by U+FFFD, a `<` kept as text) moves what precedes it
into a StringBuilder, `temp`, appends the replacement and resumes the run
after the replaced input (`base/splice!`). The token's text is then temp
followed by the input up to its end; text that needed no change is copied
only when it becomes a string (`base/text`). Lexbor copies every run into its
temp buffer because it tokenizes chunk by chunk; this port reads a whole
string, so it copies only when it must.

Things that look different from lexbor on purpose:

- The CR and CRLF states (`state_cr`, `state_crlf`) only exist for chunk
  boundaries; here the CR is turned into LF where it is read (`cr-lf`).
- The pending-text bookkeeping: lexbor's `token->begin`/`tkz->begin` pair is
  one `begin` here, and `token-done!` restarts the run at the resume position.
- An attribute that duplicates an earlier name is dropped when it is named
  (`base/set-attr-name!`), but stays the tokenizer's current attribute
  (`.-attr`), so its value does not land on the earlier one.
- Parse errors are collected only when the tokenizer was made with
  `collect-errors?`; `base/parse-error` names them with lexbor's error names
  as keywords (`:unexpected-null-character`).

The html5lib tokenizer tests (vendored under `test/resources/html5lib`) run in
`buzz-parse.html.tokenizer-test`; `buzz-parse.html.tokenize-support/tokens`
is the quick way to look at tokens from a REPL.

## The tree builder

`buzz-parse.html.tree` holds the builder's state (lexbor `lxb_html_tree_t`) and
the operations the insertion modes share: the stacks of open elements and
active formatting elements, scope checks, inserting elements, characters and
comments, the adoption agency, resetting the insertion mode. The insertion
modes are fns of `[tree token]` answering false when the token must be
processed again (lexbor's `lxb_html_tree_insertion_mode_f` returning false to
reprocess), dispatched through `tree/mode-set!` by keyword like the tokenizer.

## The DOM

`buzz-parse.dom` nodes are mutable (`^:unsynchronized-mutable` fields, set with
`(set! (.-field node) v)`), one `Node` type for every kind: `type` is a keyword
(`:element`, `:text`, ...), elements carry `ns`, `tag` (a lowercase keyword)
and `cat`, the tag's category mask, computed once by `buzz-parse.html.tag/category`.
Attributes are a vector of `Attr` in source order. Text, comment, cdata and
processing-instruction data is in `data`; a document-type keeps its public and
system ids in `extra`; a template's content fragment in `content`; a
document's head and body in `head` and `body`.

## The CSS selector engine

`buzz-parse.css.syntax` tokenizes CSS (identifiers with escapes, strings,
numbers/dimensions, hashes, delimiters, comments dropped while keeping
whitespace runs split by them). `buzz-parse.css.selectors` parses the selector
list grammar — complex/compound/simple selectors, namespace prefixes (parsed
and ignored when matching, like lexbor 1.3), attribute operators and `i`/`s`
modifiers, `An+B`, and the pseudo classes and functions lexbor 1.3 supports
(`:is`, `:where`, `:not`, `:current`, `:has`, `:lexbor-contains`, the `nth-*`
family with `of S` on `:nth-child`/`:nth-last-child`). Forgiving functions
drop invalid comma-separated entries; strict ones reject them. Balanced
`()`, `[]` and `{}` blocks nest for function argument and error recovery, as
in lexbor's component rule stack.

Matching follows lexbor's semantics, including its quirks: quirks-mode class
and id comparisons, whitespace rules for `:empty`/`:blank`, the fieldset/legend
`:disabled`/`:enabled` behaviour, `:read-write` only on input/textarea, and
the default HTML case-insensitive attribute list. `find` traverses root's
descendants in document order and reports each node once (MATCH_FIRST).

## The serializer

`buzz-parse.html.serialize` writes a DOM back to HTML following lexbor's
`serialize_ext` escaping (text escapes `& < >` and U+00A0 unless raw text,
attributes also escape `"`), void elements, template content, SVG adjusted
names, and the ext options (`:raw?`, `:pretty?`, `:tag-with-ns?`,
`:full-doctype?`, ...), exposed through `outer-html`, `inner-html` and
`write-tree`/`write-deep`.

## Writing for Jolt

Measured on Jolt 0.8.37; the numbers are why the rules exist.

- No regex in a hot path: a region matcher costs ~600 ns a call. Scan chars
  with `loop`/`case`; `clojure.string/index-of` is a native scan (~30 ns) and
  worth it only to skip long runs.
- `deftype` field writes cost ~20 ns, reads ~7 ns: state loops work on locals
  and commit fields once per token.
- Never name a local after a core fn (`rest`, `next`, `name`, `keys`...):
  Jolt lowers those calls natively and can resolve the local to the fn.
  `long` as a local name breaks destructuring the same way.
- `\r` is not a Clojure char literal; it reads as the letter r. Use `\return`.
- The analyzer rejects a var used before it is defined in file order:
  `declare` private helpers that states forward to. A macro's expansion cannot
  touch a private var of another namespace.
- `(doto x (set! .-f v))` does not compile; `(let [n x] (set! (.-f n) v) n)`.
- A `for` with a `:let` whose binding contains a `str` call followed by a
  `:when` fails to macroexpand (a Jolt bug at the time of writing); use `keep`,
  `map` and `filter` in code that shape would appear in.
- `case` over keywords and chars is cheap; prefer it to `cond` chains.

## Tests

    jolt run test        # the whole suite
    jolt --no-trace -M:test   # same, untraced, when timings matter

The tokenizer is checked against the html5lib tokenizer suite vendored under
`test/resources/html5lib` (`buzz-parse.html.tokenizer-test`) and the tree
builder against the WPT tree-construction suite vendored under
`test/resources/wpt` (`buzz-parse.html.tree-test`). Serializer, selector and
API tests live beside them.
