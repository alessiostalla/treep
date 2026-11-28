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
  owning block. Toggling a checkbox updates that block's attribute and the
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

`lisp/src/annotations.lisp` owns the annotation concept and its separate
`editor` language. `core-editor.treep` adds editor descriptions for bootstrapped
core features without modifying the core definitions. It currently presents
`feature.computed` as an owning-block checkbox, including on derived feature
concepts. The core language itself has no dependency on this presentation.

The snapshot exports `feature.editor = { widget: "checkbox", label: "…" }`.
The browser adapter maps that metadata to the rich-code-editor framework's
`BlockKind.booleanProperties` declarations. The framework renders and updates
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
pnpm test   # native Treep reader → rich document → source → native reader
pnpm build # TypeScript + Vite
```

From a Lisp image, register the repository root:

```lisp
(push (merge-pathnames "projects/treep/" (user-homedir-pathname)) asdf:*central-registry*)
(ql:quickload :treep/editor/tests)
(asdf:test-system :treep/editor)
```
