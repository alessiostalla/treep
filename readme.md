# Treep

If Lisp is a LISt Processor, Treep is a (syntax) TREE Processor. A dedicated high-level language to design languages (also known as DSLs), written on top of the Common Lisp Object System, CLOS.

## Design Decisions

- *Objects are code* while Treep, like Lisp, follows a "code-is-data" approach, the constituents of the code are different: Lisp is defined in terms of CONSes and symbols (plus other necessary objects such as numbers and strings), while Treep is defined in terms of CLOS objects. Homoiconicity is given by the fact that Treep has primitives to define, combine and manipulate those objects, and to interpret them as code. Additionally, Treep gives its CLOS objects a well-defined syntax so they can be printed to text and read back.
- *No symbols* In Lisp, symbols fulfill mainly two needs: providing  _identity_ and a _mapping_ between names and identities. Historically, symbols were in the language before strings were introduced, so they sometimes doubled as a crude means to represent character data, but that's long become obsolete. In Treep, we have forms with _identity_, and some forms act as _namespaces_ for _mapping_ names to identities. So, the need for built-in symbols is not as strong as in Lisp.
- *Paths* Also, historically in Lisp there was a single global namespace for symbols, and when that became potentially too overcrowded, packages were introduced, providing one additional layer of disambiguation. Still, package names live in a single global namespace in most Lisps. In Treep, we support multi-layered paths that can represent complex structures such as project:module:package:class:member.

### Symbols and Compiling to Lisp

While Treep itself has no symbols, being defined in terms of CLOS objects and metaobjects implies the use of symbols at some point. Treep solves this by using uninterned symbols until the code is compiled to Lisp. When that happens, a target package is designated (by the user, or automatically by the system): Treep will import all the relevant uninterned symbols into that package, thus making the objects and classes conveniently accessible from Lisp.

Lisp `defconcept` declarations generate Treep features from named CLOS slots, including inherited slots in declaration order. The metadata retains
feature kinds, multiplicity bounds, computed and transient flags, and Lisp slot mappings;
subclass overrides use the effective slot declaration. Computed fields remain
visible in the model and are omitted when writing instance data. The Boolean
`transient` feature also omits a field from instance serialization; for example,
`(attribute name:"cache" transient:#t)`. Both flags default to `#f`.

## Boolean values and absence

Treep's Boolean literals are `#t` and `#f`. They read as `cl:t` and the
symbol `treep:f`, respectively. `treep:f` is distinct from Lisp
`nil`, which denotes an absent value or an empty collection. For example, an
unset multiplicity maximum remains `nil` (unbounded); it is not false.
When inspecting Treep values from Lisp, compare false with `(eq value 'treep:f)`.

## ASDF systems

Add Treep files to an ASDF system with the `treep:source-file` component type. Load
Treep as a system definition dependency so that the component class is available
when ASDF processes the system definition:

```lisp
(asdf:defsystem "my-system"
  :defsystem-depends-on ("treep")
  :depends-on ("treep")
  :components ((:file "packages")
               ("treep:source-file" "language"
                :depends-on ("packages"))
               (:file "main" :depends-on ("language"))))
```

During ASDF `compile-op` and `load-op`, each file starts with the current
`treep:*language*`. Top-level concept definitions extend that language. A
`(language ref:~example)` form selects a different registered language for
subsequent forms, so one file can extend several languages. The selection is
local to that file; it does not change the caller's `*language*`. Language
definitions register with `treep:*system*`, and ordinary forms become system
roots. Plain `treep:load` remains a reader returning forms without installation.
The selector’s `ref` resolves against available languages; it is a reference
feature, rather than a string attribute. Bare paths are shorthand for `ref`
objects in reference and containment features: `(language ref:~treep)` is equivalent to
`(language ref:(ref path:~treep))`. The shorthand also works in reference and containment lists,
such as `superconcepts:[~base]`. Paths in attributes and at the top level remain
literal path values. The writer uses shorthand for path-backed refs in reference
and containment features unless they have persistent annotations; annotated refs keep their
explicit form. Runtime-only source-location annotations do not prevent shorthand.
In expression containments, `node:~root` is equivalent to
`node:(ref path:~root)`. To pass a literal path as an expression value, use
`(constant value:~root)`.

Associate a Lisp package with a language using an annotation:

```treep
@(lisp-package name:"MY-SYSTEM")
(define-language name:"my-language" concepts:[
  (concept name:"node")
])
(language ref:~my-language)
(concept name:"another-node")
```

Both concepts are installed into the language's package. Define that package
in a preceding Lisp component; a missing package or duplicate package annotation
is an error. Without this annotation, no Lisp package is selected. The ambient
Lisp `*package*` does not choose a destination. Core language forms remain
readable after switching to an independent language.

Treep files are read from source in each phase; they do not produce FASLs.
Definitions are installed as they are read, so later forms can use concepts
defined earlier in the file. Installation allows redefinition, following
`treep:install`'s default behavior. Use `:depends-on` for later components that
need the definitions at compile or load time. Language-to-package installation
also applies to explicit `treep:install` calls.

Treep's own source files start with `(language ref:~treep)`. The bootstrapped
Treep language carries the `lisp-package` annotation selecting `TREEP`.

Treep keeps its `treep` system name. A small independent `treep-asdf` system
declares the component class so ASDF can parse Treep's own system definition
before its runtime is loaded. The runtime loads before the `.treep` components.
The class is also available as `treep/asdf:source-file`; `treep:source-file`
remains the public alias after Treep loads. Merely finding the `treep` system
loads this small ASDF extension, not the Treep runtime.

## Tree operations

The five operation concepts are defined in `languages/tree-operations.treep`
and belong to the built-in Treep language. Their Lisp evaluation methods live
in `core/src/tree-operations.lisp`. Call `(treep:evaluate form environment)` to
execute a form. Each operand is evaluated once, from left to right, with the
same environment.

| Operation | Operands | Result |
| --- | --- | --- |
| `create-node` | `concept` | A new instance |
| `get-feature` | `node`, `feature` | The feature's value |
| `set-feature` | `node`, `feature`, `value` | The assigned value |
| `add-element` | `node`, `feature`, `value` | The resulting collection |
| `remove-element` | `node`, `feature`, `value` | The resulting collection |

The `concept` operand can evaluate to a concept definition, a concept class, a
name or path resolved in `treep:*language*`, or a `ref` to a concept. Feature
operands can reference a feature with `(ref path:~node:label)` or its fully
qualified form `(ref path:~my-language:node:label)`. Resolution includes inherited
features. The two-part form prefers a concept's feature; if no concept matches
the first part, it denotes a language-qualified concept as before. These paths
refer to feature definitions, independently of any runtime node binding.
Strings and feature metaobjects remain accepted by the Lisp-backed operations.
All operands can be nested operations. For example,
when `item` is a concept in the current language with an attribute `label`:

```text
(set-feature node:(create-node concept:~item)
             feature:(ref path:~item:label) value:"hello")
```

This creates an item, assigns its label, and returns `"hello"`. A concept can
also be computed by a `get-feature` operation rather than given as a path.
Nested `get-feature` operations navigate children or descendants.

Numbers, strings, paths, and other ordinary values evaluate to themselves.
`(constant value:...)` returns its value without evaluating it; use a constant
to supply an existing runtime node without treating it as executable code.
For example, Lisp can place an existing node into an operation read from text:

```lisp
(let ((expression (treep:read-form
                   (make-string-input-stream
                    "(get-feature feature:(ref path:~item:label))"))))
  (treep:set-feature expression "node"
                     (make-instance 'treep::constant :value existing-node))
  (treep:evaluate expression nil))
```

Collection operations work on list-valued features with multiple multiplicity,
including containments and references. An unbound collection starts empty for
these operations. Addition appends; removal removes the first `eql` match and
leaves the collection unchanged if no match exists. Collection writes enforce
declared minimum and maximum sizes before mutation. Reading an unbound feature
still signals the usual unbound-slot error.

Containment writes reject duplicate children, cycles, and children owned by a
different parent or feature. Remove a child before inserting it elsewhere.
Removal and replacement clear old parent links; references do not change their
targets' parent links. These checks apply to the evaluated operations; the
low-level Lisp `set-feature` still does not perform general value validation.

### Complete example

[`examples/build-tree.treep`](examples/build-tree.treep) declares a node concept,
creates a source node and a root, copies the source's label to the root, builds
two levels of children, and removes one child. Changing the source's label
after the copy leaves the root's label intact. The resulting tree is
`root -> kept -> leaf`, with `removed` detached.

`let` introduces local bindings for a sequence of body expressions:

```treep
(let bindings:[
  (binding name:"source" value:(create-node concept:~node))
  (binding name:"root" value:(create-node concept:~node))
] body:[
  (set-feature node:~root feature:~node:label value:"example")
  (ref path:~root)
])
```

Initializers run once, left to right, in the outer environment; they do not see
sibling bindings. The body runs in a local environment with those names in
effect, and returns its last value (`nil` for an empty body). Nested `let`
blocks inherit and may shadow outer bindings. Duplicate names in one binding
list are errors. Local bindings do not leak into the caller's environment;
mutations to shared tree objects remain visible.

A `ref` with an unqualified path reads the environment, including bindings whose
value is `nil`. Explicit reference targets take precedence; otherwise unresolved
names fall back to concept or feature lookup in the current language. Binding
lookups are not cached, so a parsed program can run independently more than once.
Standalone `binding` expressions still require a hash-table environment and
assign into it; within a `let` body they assign into the local environment.

The following Lisp driver connects the example's data language to Treep and
returns the constructed root. All bindings and tree operations are in the Treep
file; language composition currently needs this Lisp setup.

```lisp
(with-open-file (stream (asdf:system-relative-pathname
                        "treep" "examples/build-tree.treep"))
  (let ((treep:*language* (treep:read-form stream)))
    (setf (treep::used-languages treep:*language*) (list treep:*treep*))
    (let ((root nil))
      (dolist (form (treep:load stream treep:*language*) root)
        (setf root (treep:evaluate form nil))))))
```

`test-complete-tree-example` runs the same parsed `let` twice and checks the
resulting tree, parent links, independent instances, and absence of leaked bindings.

## Rich-code documents

The local [rich-code editor integration](editor/README.md) uses the sibling
`rich-code-editor` project to view the reflected Treep core language and edit
Treep programs as documents. It supports nested code blocks, semantic string
properties, document prose, `.treep` import/export, rich-document JSON, and
validation with Treep's native reader. Start it with `pnpm install` and
`pnpm dev` in `editor/`, then open <http://127.0.0.1:5175/>.

The separate `treep/editor` system in `treep.asd` supplies effective concept metadata and
syntax snapshots. The integration reads programs without installing or
evaluating them. See the editor README for setup and current boundaries.

## LionWeb conversion

LionWeb support is optional. Load `(ql:quickload :treep/lionweb)` after making
`lionweb-common-lisp` available to Quicklisp. The base `treep` system has no
LionWeb dependency.

```lisp
(let* ((conversion (treep/lionweb:make-conversion))
       (lion-language (treep/lionweb:convert-language conversion my-language))
       (chunk (treep/lionweb:convert-instances conversion my-root)))
  (declare (ignorable lion-language))
  (lionweb:write-json-chunk chunk))
```

`convert-language` maps concepts, inheritance, features, multiplicities, and
language dependencies to LionCore. `convert-instances` accepts one root or a
list of roots. It includes containment descendants and nodes reached by
references, then follows those nodes' containments and references as well.
The conversion context assigns IDs by object identity; reuse it to keep IDs
consistent across chunks. `treep/lionweb:converted-id` returns an assigned ID,
and `treep/lionweb:converted-languages` returns all produced LionCore languages.
Treep attributes without a declared primitive type become LionWeb `String`
properties. Unresolved Treep `ref` values raise an error because their target
nodes cannot be included. Treep concepts with multiple direct superconcepts
raise an error because LionWeb concepts have one base concept.

## License

To the general public, Treep is distributed under the AGPL license, which is quite strict.
However, individuals and organizations that want to use Treep for their purposes may obtain a friendlier license (either for free or for a fee, depending on the intended use). Please write to the author.
