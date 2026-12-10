# Treep rich-code editor

This local app integrates Treep with the sibling `../../rich-code-editor`
repository. It uses that project's `@rich-code/core` registry, ProseMirror
NodeViews, semantic marks, commands, menus, and undo support. The sibling editor library provides language-defined owning-block property
controls; use the updated checkout together with this integration.

## Run

Requirements: Node.js, pnpm, SBCL, Quicklisp, and Treep's Lisp dependencies.
Keep the repositories next to each other:

```text
projects/
  treep/
  rich-code-editor/
```

```sh
cd ~/projects/treep/editor
pnpm install
pnpm dev
```

Open <http://127.0.0.1:5175/>. The development server supplies the local Treep
reader endpoints; `pnpm build` checks the client and produces frontend assets,
but those assets need the reader endpoints to be usable when hosted elsewhere.
This is a local development integration, not a deployed service.

Set `TREEP_SBCL` to a different SBCL executable, or `TREEP_QUICKLISP_SETUP` to
the full path of Quicklisp's setup file if it is outside `~/quicklisp`.
Compiled Lisp artifacts go into the operating system's temporary directory.

## Use

- **Core language** opens a reflected description of the running Treep core.
  It shows effective persistent features, including inherited and bootstrapped
  CLOS slots that are absent from some core concept definitions. This is a
  flattened schema projection; editing it does not change the running core's
  implementations or evaluation methods.
- **Tree example** opens `examples/build-tree.treep` as an editable document.
- **Open file** reads `.treep` source or reopens a saved `.treep.json` document.
- String attributes appear as marked text. Edit them directly, or select prose
  and use **Mark as …** to assign an attribute. An empty string remains a value
  block. Other literals retain Treep syntax; uncheck **String value** when
  entering a number or path such as `~node:label`.
- Boolean properties annotated with `editor:checkbox` appear directly on their
  owning block in feature order. Toggling a checkbox updates that block's attribute and the
  generated source, with undo/redo support. Unannotated values use normal
  literal editing; presentation is never inferred from `#f` alone.
- Insert nested blocks using **Block type**, **Assign to feature**, and
  **Insert child or root**. Use a list for a feature with multiple multiplicity,
  then insert its items inside it. Choose **At document end** to add root forms.
  **Feature** changes the active block's role. The editor permits intermediate
  invalid structures; source export reports duplicate and unassigned fields.
- **Add prose** adds document text. **Save document** preserves prose, marks,
  concept metadata, and code structure in a JSON file. **Export .treep** writes
  semantic code; unmarked prose is omitted with an on-screen notice.
- **Validate with Treep** reads the generated source. **Read source** replaces
  the document with the source textarea's contents. An unsuccessful read leaves
  the current rich document intact.

Reading, validation, and schema reflection never install or evaluate the
submitted program. Each request runs in a fresh SBCL process. Newly declared
languages become available to subsequent `(language name:"…")` directives in
that document; the editor's reading context keeps core concepts available too.
After changing language definitions, use **Read source** to rebuild the palette
from those definitions.

## Display names

Apply `@(editor:block-label text:"Language")` to a concept definition to give
its blocks and menu entries an editor-only name. The core editor description
in `core-editor.treep` uses this annotation for `define-language`. It appears
as **Language** in the editor; its concept identity and exported source syntax
remain `define-language`.

## Language-defined checkboxes

The optional editor module defines the `editor:checkbox` annotation. Attach it
to a single-valued attribute in a language definition:

```text
(define-language name:"settings" concepts:[
  (concept name:"settings" features:[
    @(editor:checkbox label:"Enabled")
    (attribute name:"enabled")
  ])
])
(language name:"settings")
(settings enabled:#f)
```

The annotation selects the widget; its optional `label` defaults to the feature
name. It is inherited with the feature. Checkbox annotations on containments,
references, or multiple-valued attributes are rejected. Annotated values must
be `#t` or `#f`; missing values remain absent until edited. False is preserved
explicitly. See `examples/checkbox-properties.treep` for a complete example.

Absent Boolean properties have an indeterminate checkbox, explicit `#f` is
unchecked, and `#t` is checked. `#f` reads as `treep:f`, not Lisp `nil`.
Nil-valued single features are omitted rather than rendered as false. In
particular, an unbounded multiplicity's absent `max` is no longer shown as `#f`.

## Multiplicity text values

Multiplicity uses editor-only text nodes selected by `editor:text-syntax`.
The core editor descriptions apply it to the `multiplicity` concept and the
inherited `feature.multiplicity` containment:

```text
@(editor:text-syntax name:"multiplicity")
(concept name:"multiplicity")
```

| Bounds | Editor text |
| --- | --- |
| `(0, 1)` | `?` |
| `(1, 1)` | hidden (mandatory) |
| `(0, nil)` | `*` |
| `(1, nil)` | `+` |
| `(m, n)` with finite `n` | `{m, n}` |
| `(m, nil)` otherwise | `{m, nil}` |

Bounds must be nonnegative integers, with a finite maximum at least the minimum.
The parser accepts surrounding whitespace, whitespace within braces, and
arbitrary-sized integers without rounding. The old word spellings and `m+` remain readable for compatibility; saved legacy values are upgraded to the compact notation. Empty text,
`nil`, `#f`, fractions, negative bounds, reversed ranges, trailing junk, and
other forms are parse errors, shown with a red squiggly underline and a message on hover over the text. An omitted optional feature remains absent;
an existing text value with empty content is an error. Delete the value block
to remove an optional feature.

Type directly in the multiplicity span after the name. Errors are shown with a squiggly underline and hover message
and in the source status; invalid text remains editable and is retained by
**Save document**. Use `examples/multiplicity.treep` to try all display forms.

The document stores the exact text in a `treep_text_value` editor node.
**Export editor source** writes an `editor:text-value` Treep node with `syntax`,
`text`, `target`, and the retained `original` source value. For example:

```text
(editor:text-value syntax:"multiplicity" text:"?"
  target:"treep:multiplicity" original:(multiplicity min:0 max:1))
```

`text` is authoritative editor input; `original` is retained data, not a
substituted or updated semantic value. No Treep evaluation or tree-substitution
pass has been implemented. **Validate with Treep** is disabled while editor-only
text values are present, and parse errors disable source export. Rich-document
JSON remains the complete save/reopen format, including invalid input and prose.
Editor source containing placeholders inside language definitions cannot yet be
processed to rebuild a language; reopen the rich-document JSON in that case.
Simple editor text values can be read back as editor nodes without substitution.

## Feature order

Default order is inherited features first, followed by each concept's declared
features in definition order. Repeated or overridden inherited features keep
their existing position. Multiple inheritance visits bases left to right and
includes each inherited feature once. Bootstrapped Lisp concepts use direct
CLOS slot declaration order when no complete Treep definition is available.
Checkboxes use that same order among text and nested features; their values
remain attributes on the owner, not separate document blocks.

Attach a concept-level annotation to override presentation order:

```text
@(editor:feature-order names:["computed" "name"])
(concept name:"item" features:[
  (attribute name:"name")
  @(editor:checkbox label:"Computed")
  (attribute name:"computed")
])
```

Listed features appear first in the specified order; unlisted features retain
their default order afterward. Names must identify distinct effective features
of that concept, including inherited ones. This changes editor presentation;
source export retains the definition's feature order. Free prose remains
document content rather than a language feature.

`lisp/src/annotations.lisp` owns the annotation concept and its separate
`editor` language. `core-editor.treep` adds editor descriptions for bootstrapped
core features without modifying the core definitions. It currently presents
`feature.computed` as a true-only chip with a **Toggle computed** command, including on derived feature
concepts. The core language itself has no dependency on this presentation.

The snapshot exports `feature.editor = { widget: "checkbox", label: "…" }`.
The browser adapter maps that metadata to the rich-code-editor framework's
`BlockKind.attrs` declarations with `type: "boolean"`. The framework renders and updates
those controls generically; Treep-specific NodeViews are unnecessary. Controls
live outside editable content; their values are persisted as owner attributes,
then extracted back to Treep features. Old nested checkbox/value nodes are
migrated on opening a document when its metadata requests that presentation.

The editor reader includes the `editor` language. Other Treep applications
reading annotated source must load this module and include
`treep/rich-code:*editor-language*` in their reading context.

## Boundaries

The independent `treep/editor` ASDF system in `treep.asd` exposes `document-snapshot` and
`core-snapshot`, returning JSON-ready syntax trees and effective concept
metadata. Its Lisp source and tests live under `editor/lisp/`; Treep core has no editor
components or editor dependencies. The browser adapter generates block and property-mark types from that
metadata and extracts Treep source. This direct bridge preserves path values,
unresolved `ref` forms, and untyped literal values without forcing them into
LionWeb property types. Treep's existing LionWeb integration remains separate.

Source is normalized on export: formatting and original feature order are not
preserved. Runtime-only annotations and computed/internal slots are excluded.
This does not provide execution, live synchronization with another Lisp image,
or reference resolution/navigation. Validation currently means acceptance by
Treep's reader; it does not establish type correctness or required-feature
completeness. Keep rich-document JSON to retain prose and semantic marks.

## Verify

```sh
pnpm test   # syntax, native reading, document persistence, and editor source
pnpm build # TypeScript + Vite
```

From a Lisp image, register the repository root:

```lisp
(push (merge-pathnames "projects/treep/" (user-homedir-pathname)) asdf:*central-registry*)
(ql:quickload :treep/editor/tests)
(asdf:test-system :treep/editor)
```

`@(editor:inline-value)` on a feature with `editor:text-syntax` places its text
inline on the owning block, without a nested value block. It follows feature
inheritance and declaration order. The core editor overlay applies this to
`feature.multiplicity`; the core containment model is unchanged. Without this
annotation, text syntax retains its block presentation (including standalone
multiplicity forms). Inline values preserve their exact text, original source,
parse errors, and normal text undo in rich-document saves. Older nested text
values are upgraded on reopening when the document's feature metadata requests
inline presentation.

Parsing is integrated through rich-code-editor's `BlockKind.parse` hook and its
standard `parseErrorsPlugin`. The framework owns diagnostic decoration, hover
messages, and updates after edits/undo. Treep's `TextValueBlock.parse` supplies
`parseTextValue`, which dispatches to the Treep multiplicity parser. Treep keeps
its grammar, source retention, and export rules; the framework has no dependency
on Treep concepts or syntax.

Inline parsed properties such as multiplicity use the framework’s plain span
presentation and can be placed directly after a marked name. Select prose and choose **Mark as multiplicity**, just as you
would use **Mark as name**. The insert menu and sidebar use the same commands:
choose an attribute, then insert or mark its text without choosing a separate
block type. With no selected prose, insertion puts the cursor in a new field,
ready for typing. Existing single-valued parsed fields cannot be duplicated;
invalid text remains editable and gets the framework's squiggly diagnostic.
Multiplicity remains a containment in the Treep model.

The code presentation uses framework-owned hover-only borders with fixed border
widths and padding, avoiding hover layout shifts. `editor:flag` configures a
true-only chip and its command; `editor:inline-value after:"name"` configures
multiplicity as an unlabeled suffix after the name. **Ctrl+Enter** combines
insertion and block commands, including from inside a suffix; **Toggle computed** supports undo.
Mandatory multiplicity is hidden at rest; **Edit multiplicity** selects and reveals
its retained text so it can be changed.

List containers have no indentation, label, or border. Their names appear when
hovering an element. Empty lists take no space; Ctrl+Enter on the owner offers
child insertion directly into its lists, including empty ones.
The Treep core model is unchanged.

### Paths

Path values are editable links showing `node:label` rather than `~node:label`.
Click to edit their text; Ctrl/Cmd-click follows an unambiguous named definition
in the current document. Unresolved paths remain editable and use the framework's
unresolved-reference underline. Navigation never evaluates Treep code.

Source export restores the `~` prefix. Save document retains typed paths and
invalid edits; malformed paths show the standard parse diagnostic. Existing saved
raw path literals are upgraded when opened, while strings beginning with `~`
remain strings. Choose **Path** in the block palette to insert a new path value.

### Default inline blocks

The editor module supplies semantic feature descriptions to rich-code-editor.
The shared editor renders a node inline when it has exactly one single-valued
attribute or reference, or one single-valued containment whose current child
renders inline. Treep's inherited `annotations` list is metadata for this count.
For example, `create-node` containing a path or a compact `ref` renders on the
same line; a larger contained expression expands it. This is presentation only:
Treep values, rich document structure, prose, source export, and saved files are
preserved.


The tree example uses a `let` block with local `bindings` and a `body`. Ctrl+Enter
on the owner offers insertion into both lists. Path links in the body follow
lexical bindings, including shadowing; initializer links use the outer scope.
