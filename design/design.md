# xi — design notes

Working document for xi: how cfg configuration becomes stages pipelines. **Status:** core's pipeline decoder is
implemented — `Xi`, `StageBuilder`, `Pipelines`, `StageSpec`, `XiError` — and so are util's helpers for writing
builders and lib's builders for the stages of stages-lib and stages-cats, named in its `reference.psi`; no spark
stages yet.

§2 lists what is settled, §9 what is still open, and §10 logs how each decision was reached, so that a later
session does not reopen a question that was already argued through. Add to §10 rather than silently editing
§2. None of the signatures below are settled; read them for intent, not as a contract.

## 1. What xi is for

xi turns [cfg](https://cfg.h8.io/) configuration into [stages](https://stages.h8.io/) pipelines: it reads a
cfg node tree and builds stages wired together, so that a pipeline can be described in a config file rather
than in code. The logic of that conversion is domain-agnostic; the stages it builds are not, and come from
domain modules, Apache Spark being the first.

## 2. Decisions already taken

| Decision | Where |
| --- | --- |
| xi builds one `Stage` from a config and an input type given by its caller, and returns it with its output type; nothing else | §4 |
| xi takes the config already loaded and merged; the pipeline is its root field `xi`, a sequence of tagged nodes (being replaced: `xi` becomes a map, §9) | §4 |
| A later source replaces `xi` whole; what is to be overridden lives outside it and is reached with `${…}` | §4 |
| The pipeline is built whole before it runs, a dry run being the build alone; builders have no side effects | §4 |
| An unknown field in `xi` is an error; the fields of `xi` are core's, a module's `reference.psi` setting only `xi.stages`; presets live outside `xi` | §9 |
| A pipeline is a `Stage`: a list of tagged nodes folded with `~>`, nesting wherever a stage takes a stage; an empty list is `Identity`, one tagged node alone a pipeline of one stage | §4 |
| Configs are Psi or YAML; a tag is a node tag, written in the source, and nothing else | §5 |
| Four modules: core (reading the config and building the pipeline, nothing more), util (helps write builders), lib (builders for the stages of stages), spark (Spark-bound stages) | §3 |
| util holds only what helps write a `StageBuilder`; core does not depend on it | §3 |
| spark is built for Scala 2.13 only; core, util and lib are cross-built over 2.13 and 3.9 | §3 |
| Spark stages work on `DataFrame`, not on a typed `Dataset[T]` | §3 |
| The tag selects the builder; a tag is a name, looked up in one table of names, and never an FQN | §5 |
| A name's FQN is resolved lazily: only the tags a pipeline uses, each once | §6 |
| The table is `xi.stages` alone; each module with stages ships its entries in a `reference.psi`; core has none | §5 |
| Builders only, for now: a builder takes the input type and the stage's cfg `Node`, checks that its stage can be built on that input, and returns the stage with its output type; a tag never names a constructor | §6, §7 |
| A builder is any object that is a `StageBuilder`; by convention the stage's companion, in the same module, which parses its own parameters | §6 |
| core finds the builder by reflection from the FQN, and uses reflection for nothing else | §6 |
| Types are carried at runtime; a builder returns the stage together with the witness of its output type | §7 |
| Runtime types are `h8io.reflect` 0.2.2: `Type` compares as the compiler does at every depth, `Kind1`–`Kind3` build and take apart; not izumi | §7 |
| Errors are accumulated, not thrown; xi's own `XiError`, carrying as many `Location`s as the error has, none included | §8 |
| Errors accumulate in cats' `ValidatedNec[XiError, _]` | §8 |
| `StageBuilder` has no type parameter: the input type and the allowed error type are both passed in; nested pipelines through `Pipelines` | §7 |
| An error about a tag points at the tag's own location, cfg 0.8.0's `Tag`; tags are compared by name | §8 |
| lib's builders mirror the packages of stages: `identity` is `h8io.xi.lib.std.Identity`; a builder without parameters takes a null, an empty scalar or an empty container, and rejects anything else | §6 |

## 3. Modules

- **core** (`xi-core`) — domain-agnostic. Everything that turns configuration into a pipeline lives here:
  resolving a node's tag, finding the builder for it, folding chains, descending into nested pipelines,
  carrying types at runtime and accumulating errors. It knows nothing about Spark or any other domain, has no
  builder of its own and names no tag. All of `XiError` is here, `Invalid` and `ErrorTypeMismatch` included,
  which only builders make: it is sealed, and the errors of nested pipelines accumulate in one type. It
  depends on stages-lib for `std.Identity`, the empty pipeline. Cross-built over 2.13 and 3.9.
- **util** (`xi-util`) — what helps write a `StageBuilder`, and nothing else: `Parameterless`, `Raising`,
  `Binary`, `Wrapper`, `Branches`, `Widen`, `Fields`. For lib, spark and libraries of the same kind outside xi. Depends on core, which does not
  use it. Cross-built over 2.13 and 3.9.
- **lib** (`xi-lib`) — the builders for the stages of stages' own `stages-lib` and `stages-cats`, with their
  names (§5). Depends on util. Cross-built over 2.13 and 3.9.
- **spark** (`xi-spark`) — simple stages bound to Apache Spark, each with its builder next to it, plus the
  names of this domain's stages (§5). Depends on util, not on lib; Spark itself is `Provided`.

An application that wants `@identity` and the rest beside its domain's stages depends on lib as well: with core
or spark alone they are unknown tags, though an empty pipeline still builds.

**spark is built for Scala 2.13 only**, because Spark publishes no Scala 3 build. It is not going to be
reached from Scala 3 through `CrossVersion.for3Use2_13` either: `DataFrame` operations would work that way,
but `spark.implicits._` and `Encoder` derivation rest on scala-reflect's `TypeTag`, which Scala 3 does not
have. So on 3.9 the module is empty — no sources, no Spark dependency, nothing published — and the Scala 3
API docs have no spark in them. It stays in the 3.9 row of the cross build rather than leaving it, because
sbt's `+` runs a task on the aggregating root alone wherever the root supports the version, and the root
would then pull a 2.13-only spark onto a core switched to 3.9 (§10, session 1).

**Spark stages work on `DataFrame`** (`Dataset[Row]`), not on a typed `Dataset[T]`. A typed dataset needs an
`Encoder[T]`, and when the pipeline comes from config `T` is only known at runtime, where no implicit can be
summoned for it. The consequence is that a spark stage's input and output are almost always `DataFrame`: the
type computations of §7 are mostly needed by the generic stages of `h8io.stages` lib, not by the spark ones.

## 4. Pipelines

**What xi does, and all it does:** given a config and an input type, it builds the pipeline — one
`Stage` — and gives its output type. The input type is the caller's: xi accepts any, and does not
assume one (a pipeline that starts from nothing is simply one whose caller passes `Unit`). Running the
pipeline, and loading the config, are not xi's.

**The whole pipeline is built before anything runs**, so that a mistake of configuration fails before, say,
a Spark job starts, and every such mistake is reported at once (§8). A **dry run** is that build without the
run: xi needs nothing more for it, since running is the caller's anyway. For a dry run to need no
environment, **a builder has no side effects**: it opens no session, reads no file, calls no service. What
a build cannot catch is what only the data shows — a column missing from a `DataFrame` (§3) — which still
fails when the pipeline runs.

**The config arrives loaded and merged.** An application may be configured from a list of sources;
merging them is the loader's work (Psi's, which also brings YAML in through `#yaml(…)`), and xi takes the
one root map it produces. The pipeline is that map's **root field `xi`**, so a pipeline can live in the
same files as the rest of an application's settings:

```
xi: [
  @read { path: ${input.path} }
  @filter { condition: ${filter.condition} }
]
```

**A later source replaces the pipeline whole.** cfg merges maps deeply, but a sequence is replaced
wholesale and there is no append operator (cfg `design/format.md` §7), and no path addresses the element
of a sequence. So a source after the one that defines `xi` can swap the pipeline for another, but cannot
insert a stage into it or change a parameter of one. That is accepted: a value meant to be overridden is
written outside `xi`, in an ordinary map, and the stage reaches it with `${…}`, as above. Rejected: `xi`
as a map of named steps, which would make every parameter overridable but would put the order of the
pipeline on the order of the keys.

That convention holds for Psi only. cfg's YAML loader also merges a list of files, last wins, sequences
replaced, but it has no substitution step — a YAML file is taken as written, and its anchors and `<<`
reach only within one document. So a pipeline loaded from YAML files alone has no way to override a
stage's parameter short of replacing `xi`; loaded through Psi, with YAML brought in by `#yaml(…)`, it
has `${…}` again. Psi is the loader xi is designed around, and a configuration of YAML files alone is not
a case the design caters for: it works, without overrides of parameters.

**A pipeline is a `Stage`.** `Stage ~> Stage` is itself a `Stage`, so there is no separate "pipeline"
concept to model — in config as in code, a pipeline is just a stage that happens to be built out of
others: a **chain**, a list of tagged nodes, folded left with `~>` in list order. An empty list, `xi: []`,
is `std.Identity` of the input type: its output type is its input type. A single tagged node, not in a
list, is a pipeline as well — the same as a list of that one node — at every level, since the decoder is
one: `xi`'s pipeline and a pipeline parameter of a nested stage alike.

And it nests: a stage's own configuration can take **a pipeline as a parameter**. `cycles.Loop` and
`cycles.Repeat` each wrap one inner stage; `operators.And` and `operators.Or` each take two branches. The
parameter positions in those configs accept exactly what `xi` does, so the pipeline decoder is recursive
and reused wherever a stage asks for a stage. A nested pipeline's input is the input of the stage that
holds it, not the caller's: the decoder takes the input type as a parameter at every level, and only the
top level gets it from the caller.

## 5. Tags

Every stage type comes with a **`StageBuilder`**, the object that turns one config node into the `Stage`
itself. **The tag selects the builder.** A stage is written `@stage-tag stage-cfg` in Psi and
`!stage-tag stage-cfg` in YAML, where `stage-cfg` is any cfg node — null, scalar, map or sequence — and is
handed to the builder as it is. **The node tag is the only spelling:** a node with no tag where a stage is
expected is an error on that node. A stage with no parameters is `@identity null` in Psi, which needs a
value after a tag, and `!identity` in YAML — where it is an empty *scalar*, not a null: an explicit tag
takes the node out of YAML's null resolution (cfg-yaml wraps a scalar as `Node.Null` only when its tag is
`!!null`), and so does `!identity ~`. A builder that takes no parameters has to accept both.

**Configs are Psi or YAML**, because those are the loaders that produce node tags. The HOCON/JSON loader
goes through Typesafe Config, which has no notion of a tag — every node it builds has `tag == None` — so
a pipeline cannot be written in HOCON. HOCON can still reach a config through Psi's `#hocon(…)`, untagged,
which makes it a place for the parameters a stage refers to with `${…}` (§4), not for stages. Dropped with
this (§10, session 2): the three spellings the first draft carved out of map structure for HOCON — a `_`
key holding the tag, a single-key map, a bare scalar — and their errors, `AmbiguousMap` and
`NonScalarTag`.

**A tag is a name, never an FQN.** It is looked up in one table that maps names to the FQNs of builders —
`xi.stages` (§9), and whatever else that table turns out to be assembled from — and a tag missing from it
is an `XiError` saying so, not a class not found. There is one namespace and one lookup, at every level of
nesting. Names depend on the domain the pipeline is written for, so each domain module brings its own
(spark has them for its stages); two domains that both define `filter` are told apart in the table, once,
under names of the author's choosing, not at every use. A tag follows Psi's key rule, so a name never needs
backticks, as an FQN with its dots would have.

**The table is `xi.stages`, and only that** — there is no table in code. A module with stages, such as lib
for `identity`, the cycles and the operators, ships a `reference.psi` holding its entries:

```
// reference.psi of xi-spark
xi.stages {
  filter: h8io.xi.spark.Filter
  read: h8io.xi.spark.Read
}
```

Psi's `standard()` reads every `reference` on the class path, then the application's own config over them,
and `withReferences(urls*)` does the same for a config given as files; both look through the thread's
context classloader, as §6 does, so references in user jars under Spark are found. An application loading
with plain `apply(urls)` reads no references and brings them in itself with
`#include(resource: "reference")*`. A YAML-only configuration has none of this and writes the entries it
needs by hand, which §4 already accepts.

## 6. Builders and their lookup

**Builders only, for now.** What builds a stage from config is a builder: it takes the input type and the
cfg of that one stage, checks that its stage can be built on that input, and if so builds it, returning the
stage with its output type. Other ways — a factory method, say — may be added later; none is designed now.

**A builder is any object that is a `StageBuilder`.** By convention it is the stage's companion, in the
same module as the stage: `object Filter extends StageBuilder` next to `class Filter`, so the FQN of
the stage and of its builder are one string. But nothing requires it: any other `StageBuilder` object, named in
`stages` by its own FQN, serves as well. **lib's builders, for stages of the stages library, mirror its
packages**: `std.Identity` is built by `h8io.xi.lib.std.Identity`, and `cycles.Loop` by
`h8io.xi.lib.cycles.Loop`. A builder that takes no parameters accepts the two spellings of none
(§5), a null and an empty scalar, and also an empty map or sequence, `{}` and `[]`; anything with something
in it is rejected. It parses its own parameters from the config
node. **core finds it by reflection**, from the FQN: it loads the class of the object (`<FQN>$`) and takes
its `MODULE$`, which both 2.13 and 3.9 emit for an object. Reflection is used only to *find* the builder —
core never calls a stage's constructor or reads its parameters itself. Three things this lookup has to get
right:

1. **Check before initializing.** The tag comes from config, which is effectively outside input, and
   `Class.forName(name)` with initialization runs the static initializer of whatever class it names. Load
   with `initialize = false`, check `classOf[StageBuilder].isAssignableFrom(cls)`, and only then read
   `MODULE$`. A class that fails the check is an `XiError` on the tag's node, not an exception.
2. **The right classloader.** Under Spark, user jars (`--jars`, `spark.jars`) are loaded by a classloader of
   their own, which the one that loaded xi-core cannot see into. Use the thread's context classloader, or
   one passed in explicitly — not `getClass.getClassLoader`.
3. **A precise error.** A stage class without a companion object has no `<FQN>$`, and the error has to say
   that the class has no builder, not that the class was not found.

**Resolved lazily.** Only the names a pipeline actually uses are resolved to builders, each once however
often it occurs, and an entry of the table that no tag uses is never loaded. A domain's table will name more
stages than any one application runs, and it may name classes that are not on this classpath — an optional
dependency, or spark on 3.9, where the module is empty — so resolving every entry up front would let an
unused entry break every pipeline. What is given up: a typo in the FQN of an unused entry goes unnoticed.
Checking that an entry has the shape of an FQN, without touching the class, still catches most of it early.

**The builder reads `Node`, for now.** A builder gets the stage's cfg as a cfg `Node` and reads it itself.
Decoding into case classes, à la circe, comes later, as a layer over this one — a builder for a `T` made
from a decoder of `Node` into `T` — so that it adds to the `Node` builder rather than replacing it.

## 7. Runtime types

Types are carried at runtime, because the pipeline shape is only known once the config is read. As
implemented (session 5):

```scala
trait StageBuilder {
  def apply[I, E](cfg: Node.Some, in: Type[I], err: Type[E], pipelines: Pipelines)
      : ValidatedNec[XiError, StageSpec[I, ?, E]]
}
trait Pipelines {
  def apply[I, E](node: Node, in: Type[I], err: Type[E]): ValidatedNec[XiError, StageSpec[I, ?, E]]
  def chain[I, E](stages: Node.ISeq[?], in: Type[I], err: Type[E]): ValidatedNec[XiError, StageSpec[I, ?, E]]
}
final case class StageSpec[-I, O, +E](out: Type[O], stage: Stage[I, O, E])
```

**The error type is passed in, like the input type**, and `StageBuilder` has no type parameter. A builder is
found by reflection, where a `StageBuilder[E]` would be erased to `StageBuilder` and taking it as the
pipeline's `E` would be an unchecked cast; and a builder that nests, `And` or `Loop`, has no `E` of its own,
its stage raising whatever its branches do. So each builder is told what the pipeline allows and checks it.
util's `Raising[R]` does that for a stage that raises one fixed `R`: it checks `R <:< err` and casts
next to the check, and its subclass only writes `build`. `cfg` is the node that carries the stage's tag,
handed over whole; `pipelines` builds the pipelines the stage takes, with the one table of tags the
pipeline was built with, so the table never reaches a builder on its own. Its `chain` is for a stage whose cfg is
its pipeline, `@loop [ … ]`: the tag on that sequence is the stage's own, and `apply` would build the stage again.

**`StageSpec` is the builder's result**: the stage it built, plus the witness of that stage's output type.
It exists because of erasure. A stage assembled from config is abstract — the return type is
`StageSpec[I, ?, E]`, and `?` is exactly the point: what `O` is was decided at runtime, from the config,
so nothing static remains of it. Pairing `out: Type[O]` with `stage: Stage[I, O, E]` in one value is what
keeps the erased `O` recoverable and keeps the witness from drifting away from the stage it describes.

That is what makes a chain fold: each element's `StageSpec.out` becomes the next element's `in`, and the
stages compose with `Stage.~>`. **No cast is needed at that seam.** The next stage is built on exactly the
type the previous one reported, and taking the `StageSpec[I, ?, E]` as a method's type parameter,
`StageSpec[I, O, E]`, lets the compiler check `first.stage ~> second.stage` itself. A comparison of types is
needed inside the builders that require a relation between types — `Loop`, whose inner stage must be an
endo; `Unlift`, whose input must be an `Option` — and where one of those casts, the check and the cast stay
next to each other.

**A chain resolves every tag first, then builds in order.** Every untagged stage, unknown tag and entry that
leads to no builder in the chain is reported at once; but a stage that fails to build leaves the next one's
input unknown, so the building stops there, and the mistakes of the stages after it, and of the pipelines
they take, wait for the next run.

The same `StageSpec` comes back from a nested pipeline: a builder for `And` decodes its two branches, gets
a `StageSpec` for each, and derives its own output type from theirs.

### Why runtime types at all

Because **many stages derive their output type from their input type**, and the input type is only known
once the config has been read. The stages library is full of polymorphic singletons cast to a concrete
type at the use site, where the type parameter comes from the caller and nothing else:

| Stage (`h8io.stages`) | Input | Output |
| --- | --- | --- |
| `std.Identity[T]` | `T` | `T` |
| `projections.Unlift[T]` | `Option[T]` | `T` |
| `std.Coalesce[T]` | `Either[T, T]` | `T` |
| `std.Swap[L, R]` | `(L, R)` | `(R, L)` |
| `projections.Either.Left[T]` | `Either[T, ?]` | `T` |
| `operators.And(l, r)` | `I` | `(LO, RO)` — from the branches' outputs |
| `operators.Or(l, r)` | `I` | `Either[LO, RO]` — likewise |
| `cycles.Loop(s)` | `T` | `T` (the inner stage is an endo) |
| `cycles.Repeat(s)` | `I` | the inner stage's output |

A builder for any of these cannot summon `Tag[O]` implicitly — `O` is a function of the runtime `in`, or
of what a nested pipeline turned out to produce. It has to *compute* the output tag: pass it through
(`Identity`, `Repeat`), take the input tag apart (`Unlift`, `Coalesce`), take it apart and rebuild it in a
new shape (`Swap`), or build a new applied type out of the tags two nested pipelines reported (`And`,
`Or`). And it has to check the input in the first place — `Unlift` is only applicable if
`in <:< Option[?]`, `Loop` only if its inner stage's output matches its input — otherwise the builder
reports an `XiError` against that node's `Location`.

**`h8io.reflect` 0.2.2 gives both** (session 4). `Type[T]` has `<:<` and `=:=` only, and they answer what
the compiler proves — whether `implicitly[A <:< B]` would compile — at every depth of a type, variance
included; `equals` is `=:=`, so a `Type` can be a key. `Kind1`/`Kind2`/`Kind3` are type constructors that
build with `apply` and take apart with `unapply`, through the base type, so `Some[Int]` is taken apart by
`Kind1[Option]` into `Int`:

```scala
val option = Kind1[Option]
val tuple = Kind2[Tuple2]
in match {
  case option(t) => ...          // Unlift: in is an Option, or a subtype of one; t is its argument
  case _ => ...                  // an XiError against the node
}
in match { case tuple(l, r) => tuple(r, l) }   // Swap
tuple(left.out, right.out)                     // And, from the outputs its branches reported
```

A shape `reflect` does not support — refinements, intersections, unions, literal and path-dependent types,
type lambdas — is a compile error where the `Type` is summoned, in a builder's code, never a wrong answer at
run time. Aliases are dealiased, so a `DataFrame` shows as `Dataset[Row]` in a message. **A `Type` is not
`Serializable`**: harmless while it lives on the driver, through the build, but it must not end up in a
stage's closure that Spark ships to executors (§9).

## 8. Errors

Errors are accumulated rather than thrown, so that a bad config reports every problem with its source
`Location` at once. **The error is xi's own `XiError`, not cfg's `NodeError`**, because an error of xi is
not always about one node: a mismatch of types at the seam of two stages is about the output of one and the
input of the next, and a missing field such as `pipeline` is about a node that is not there, so only its
parent can be pointed at. An `XiError` carries as many `Location`s as its error has, none included.
**Errors accumulate in cats' `ValidatedNec[XiError, _]`**, cats-core a direct dependency of core (session 5).
`XiError` is sealed; a builder's own complaints, about its cfg or its input, are `XiError.Invalid`.

The build reports as much as it can in one run: a field of `xi` too many, a stray tag, every bad entry of
`xi.stages` (used or not, its shape only) and the pipeline's own mistakes all together — the pipeline's
only once the table is well-formed, since its tags are looked up there.

**An error about a tag points at the tag**, not at the node it is written on: a tag missing from
`xi.stages` is reported where `@fliter` is written. The two differ more often than they seem. After a merge
the tag kept is the one written last, while the value may come from another source, and the node's location
is then a merged one; and a graft such as `- $presets.strict` brings a tag written in `presets` into
`pipeline`, where the mistake is not to be fixed. cfg 0.8.0 gives that: a node's tag is
`Tag(name: String, location: Location)`, not a bare `String`. `Tag` is a case class, so its equality takes
the location in too, and two `@filter` written in two places are not equal: **xi compares tags by `name`**,
looking one up in `xi.stages` by it, and keeps the `Tag` whole only to report it. Under YAML the tag's location is less exact than under Psi: SnakeYAML marks where a node's
properties start, so an anchor before the tag (`&a !t x`) moves it to the anchor.

## 9. Open questions

### The format of `xi` (session 3, in progress)

xi starts from the config: what it is for is that pipelines are convenient to write, so the format is
settled first and the code follows it. Agreed so far:

- `xi` is a **map** with at least two fields: **`stages`**, a mapping of stage tags to what builds the
  stage (a builder — the only kind for now, §6), and **`pipeline`**, the sequence of `@stage-tag stage-cfg`
  that `xi` itself used to be (§4). `stages` is a map, so it merges across sources and each can add tags;
  `pipeline` is a sequence and is still replaced whole.
- **An FQN in `stages` names a builder**, an object that is a `StageBuilder` (§6) — the stage's
  companion by convention, any such object in fact — checked by reflection, not declared by the author.
- **An entry in `stages` is an FQN, a scalar, and nothing more.** No tags derived from others: a stage
  with its cfg preset is written with Psi's injection (cfg `design/format.md` §9), not by xi. `$a*` among
  the fields of a block puts `a`'s fields there; what follows overrides them as `:` merges, maps deep and
  anything else replaced, and a `:=` after it replaces whole. The injected fields keep their own
  locations, and Psi reports a cycle of substitutions itself. A graft, `- $presets.strict` with
  `strict: @filter { mode: strict }`, brings a whole stage, its tag included, but cannot be added to.

```
presets {
  strict { mode: strict, options { a: 1, b: 2 } }
}
xi {
  stages {
    filter: h8io.xi.spark.Filter                          # an FQN, the builder found by reflection
  }
  pipeline: [
    @filter { $presets.strict*, condition: "x > 0" }      # the preset, plus a field of its own
    @filter { $presets.strict*, options := { c: 3 } }     # the preset, with options replaced whole
  ]
}
```

- **A tag in `pipeline` is a name from one table, never an FQN** (session 4, §5). **The table is
  `xi.stages` and nothing else**: no table in code. Each module with stages ships a
  `reference.psi` with its own `xi.stages { … }` entries, which Psi's `standard()` and `withReferences(…)`
  read from the class path by themselves (cfg `design/format.md`, "A program that names no source").
- **An unknown field in `xi` is an error** (session 4): a misspelt `pipline` fails the build, not the run.
  The fields of `xi` are core's alone; a module's `reference.psi` sets nothing but `xi.stages`, so that a
  module never brings a field the core in use does not know.
- **Presets live outside `xi`**, as `presets` above (session 4): xi never reads them, and
  `$presets.strict*` is shorter than any path into `xi`.
- **How `xi.stages` merges is Psi's, not xi's** (session 4). A later source redefining a tag, and two
  modules' references naming one, are merges xi never sees: it takes the merged tree, which does not record
  that a key was set twice. xi neither warns nor checks; the application's own `xi.stages`, read over the
  references, is where a collision is settled.
- **An unknown field in a stage's cfg is an error**, `@filter { conditon: … }` (session 8): a builder that ignores
  it lets a dry run pass and the pipeline run wrong. This is a convention for the authors of builders, not a
  guarantee: they read `Node` themselves (§6), so core cannot enforce it. util's `Fields`, given the names a
  builder knows, reports the rest.

### The builders of lib (sessions 7 and 9, to go through in the next session)

The code of PR #200 already does what is under "now"; none of it is agreed with the user yet.

1. **`countdown` of zero or less.** Now: an error. Stages' own factory makes a `DeadEnd` of it, a pipeline that
   silently yields nothing. Recommended: keep the error.
2. **`coalesce` of unrelated types**, `Either[Int, String]`. Now: an error; only the wider of two related types is
   taken. The other way is `Any`, which moves the mistake to a later stage. Recommended: keep the error.
3. **A constant that is not a `String`.** Now: `@const 42` yields `"42"`, a cfg scalar being a string. A typed one
   needs a way to write the type, `@const { type: int, value: 42 }` say, which stays free: a map is an error today.
   Recommended: `String` only, until a pipeline needs more.
4. **When the time of `@global-soft-deadline` starts.** Now: when the pipeline is built, since the stage takes its
   start when it is created (§4), so a pipeline built ahead and run later has less of it left. To start it at the
   first run takes a change in stages, or a stage of xi's own around it.
5. **The cfg of a stage whose only parameter is a pipeline.** Now: a sequence, `@loop [ … ]`, even for one stage,
   `@lift [ @step null ]`; with other parameters the pipeline is in the field `stage`. The other way is a field
   always, `@loop { stage: … }`: uniform, and open to new parameters, but longer. Recommended: keep the sequence.
6. **The error type of `safe`.** Now: the pipeline around it has to allow `Either[Throwable, _]` or a supertype of
   it, and its own pipeline is allowed what is allowed in the `Right`. One that allows `String` only, say, cannot
   have `@safe` at all. Recommended: keep, as it is what the type of the stage says.
7. **The tags of the projections.** Now: `either-left`, `either-right`, `tuple2-left`, `tuple2-right`, beside
   `ior-left` and `ior-right`, but `valid` and `invalid` with no prefix. To settle: these names, and whether the
   last two become `validated-valid` and `validated-invalid`.

### Other questions

- **A `Type` in a stage's closure.** `h8io.reflect.Type` is not `Serializable` (§7). Builders use it on the
  driver, and nothing yet puts it in a stage; if a stage ever needs its type when it runs, the `Type` has to
  be serializable or kept out of what Spark ships. Settled when `StageSpec` and the spark stages are written,
  together with reflect.

## 10. Decision log

Each entry records what was chosen, and — where it matters — what was rejected and why. A rejected
alternative listed here should not be re-proposed without new information.

### Before session 1 — the first draft

Carried over from the first draft (`Tagged`, `StageBuilder`, `StageSpec`, written against cfg-schema and
of which `Tagged` was removed with it): a pipeline is a `Stage`, in two spellings, nesting (§4); the four tag spellings, three of
them a crutch for HOCON (§5); types carried at runtime with `StageSpec` pairing a stage and its output
witness (§7); accumulated errors (§8); izumi-reflect argued for over `h8io.reflect` (§7, §9).

### Session 1 — 2026-11-23

- **Two modules, core and spark.** core is domain-agnostic and holds all of the conversion; spark holds
  simple stages bound to Spark. core does not depend on Spark.
- **spark is 2.13 only.** Spark has no Scala 3 build. Rejected: using Spark's 2.13 artifacts from Scala 3
  through `CrossVersion.for3Use2_13` — `spark.implicits._` and `Encoder` derivation need scala-reflect's
  `TypeTag`, which Scala 3 lacks.
- **Spark stages on `DataFrame`.** Rejected: typed `Dataset[T]`, whose `Encoder[T]` cannot be summoned for
  a `T` known only at runtime.
- **Builder in the companion object, found by reflection.** The builder lives next to its stage and parses
  its own parameters; core uses reflection only to find it from the FQN (§6), with three conditions:
  check `StageBuilder` before initializing the class, use the context classloader, and report a missing
  companion as "no builder". Rejected: core instantiating stage classes by reflection from their
  constructors and the config's fields — parameter parsing would move into core and every mistake would
  surface only at runtime.
- **Aliases per domain module.** Each domain module brings its own table; core consults what it is given.
- **spark is empty on 3.9, not absent from it.** Tried first: `spark / crossScalaVersions := Seq("2.13.18")`.
  `+testFull` then failed with `Scala version mismatch: spark (Scala 2.13.18) depends on core (Scala 3.9.0)`:
  sbt 2.1.0's `Cross.scala` runs a task on the current project alone when it supports the version, and the
  root's aggregation reaches spark, which was left on 2.13. Rejected as well: dropping 3.9 from the root,
  which would leave coverage on 3.9 without the root that aggregates and gates it. So spark cross-builds
  over both and is empty on 3.9 (`sparkSupported` in `build.sbt`). This also settles the docs: `pages`
  depends on core and spark, and the Scala 3 API simply has no spark.

### Session 2 — 2026-11-23

- **What xi is for, narrowed.** xi builds one `Stage` from a config and an input type given by its caller,
  and returns it with its output type. Proposed first: every pipeline starts from `Unit`. Settled instead:
  any input type, the caller's choice — `Unit` is just what a caller passes for a pipeline that starts from
  nothing. Nested pipelines take the input of the stage that holds them either way, so the decoder carries
  the input type at every level.
- **The pipeline is the root field `xi`** of a config that arrives loaded and merged: a sequence of
  `@stage-tag stage-cfg`, `stage-cfg` any cfg node. Loading a list of sources and merging them is the
  loader's work, not xi's.
- **A later source replaces `xi` whole.** cfg replaces sequences on merge and has no append operator, so
  a later source cannot insert a stage or change one's parameter. Accepted, with the convention that what
  is to be overridden lives outside `xi` and is reached with `${…}` — which works under Psi only, cfg's
  YAML loader having no substitution. Rejected: `xi` as a map of named steps, which would make every
  parameter overridable at the price of ordering the pipeline by its keys.
  That limit was judged not to matter: YAML on its own is not a case worth designing for, YAML comes in
  through Psi's `#yaml(…)`.
- **Psi and YAML only; the node tag is the only spelling.** Dropped: HOCON as a format for pipelines, and
  with it the three spellings the first draft carved out of map structure for it (`_`, the single-key map,
  the bare scalar) and the errors `AmbiguousMap` and `NonScalarTag`. HOCON stays reachable through Psi's
  `#hocon(…)` for untagged parameters.
- **An empty pipeline is `Identity`** of the input type, at every level. Noted with it: inside a cycle
  it never returns (§9).
- **Constructor or builder, reopened** (§9). The proposal was a tag bound to "a constructor or a builder";
  session 1 had rejected core calling constructors. Not decided either way yet.

### Session 3 — 2026-11-24

- **The format first.** xi starts from the config, its aim being that pipelines are convenient to write,
  so the format of `xi` is settled before the code.
- **`xi` becomes a map** with at least `stages`, tags mapped to what builds each stage, and `pipeline`,
  the sequence `xi` itself was in session 2.
- **The kind of an FQN in `stages` is found by reflection**, not declared by a tag on the value. Rejected:
  `filter: @builder h8io.xi.spark.Filter` — explicit and precise in its errors, but more to write, and
  convenience of writing is the aim.
- **An entry in `stages` can be more than an FQN.** What it is, and the rest of the format, are open
  (§9, the format of `xi`).
- **Builder, not constructor.** A tag names a builder; core never calls a stage's constructor. Session 1's
  decision stands, and with it the constructor questions of the format go: matching map fields to
  parameter names, decoding a parameter, reading the output type from the class's `Stage` supertype.
- **A single tagged node is a pipeline**, the same as a list of that one node, at every level.
- **No special rule for an empty pipeline inside a cycle.** `@loop []` never returns, and that is the
  author's to avoid: the cycles' builders are like every other builder and do not reject it.
- **Error accumulation is decided during implementation**, not in advance.
- **izumi gets the `Any`/`AnyVal`/`AnyRef`/`Null` boundary wrong, and `reflect` fixes it only at the top
  level.** Measured, not argued; the cases are listed again under session 4, where reflect 0.2.2 answers them. The izumi-or-`reflect` question becomes how
  to have both correct comparisons at every depth and the taking-apart §7 needs.
- **The `StageBuilder` signature stays open** (§9), deliberately.
- **Presets are Psi's injections; a `stages` entry is an FQN only.** Proposed first: an entry could be
  `@other-tag cfg`, a tag derived from another with its cfg preset, merged with the use site's cfg. cfg's
  merge lives in Psi's loader, over syntax trees before resolution, with `:=` and a `MergedLocation`; a
  loaded `Node` keeps neither. So rejected: (a) xi merging `Node`s itself and (b) cfg making a merge of
  `Node`s public — both a second merge rule over a poorer representation, both without `:=`, so a use site
  could never replace a map of the preset, and (b) would add a generic `IMap` and a merged `Location` to
  cfg's API; and (c) no merge, `@strict-filter null` taking the preset as is — a preset that cannot be
  added to. Psi's `$a*`, in cfg 0.4.0 on, already does it with the one rule, `:=` and the right locations,
  and catches cycles; xi needs no code for it. Given up: presets work under Psi only (YAML's `<<` reaches
  within one document, and YAML alone is not a case designed for, §4), and the use site writes the base
  tag — `@filter { $presets.strict*, … }` — so a variant of a stage has no name of its own as a tag. This
  closes what a richer entry is, how a preset merges, and chains and cycles of derived tags; the entry
  above, that an entry can be more than an FQN, is withdrawn.
- **Builders only, for now.** A builder takes the input type and the stage's cfg, checks that its stage
  can be built on that input, and builds it, returning the stage with its output type. Other ways, the
  factory among them, may come later and are not designed now; the open question of what a factory is
  goes. `StageBuilder` and `StageSpec` illustrate the idea and are not to be followed to the letter.
- **A builder is any `StageBuilder` object**, the stage's companion by convention only. Loading `<FQN>$`
  finds a non-companion object as well, and allowing it costs nothing: a generic builder in core covers
  stages without parameters, the boilerplate that made a constructor look attractive.
- **The builder reads `Node` for now**; case classes decoded à la circe come later, as a layer over it.
  This answers what replaces cfg-schema's `Decoder`, for now.
- **`XiError` instead of cfg's `NodeError`.** An error of xi can be about several nodes — a mismatch of
  types between two stages — or about one that is absent, a missing field, so an `XiError` carries any
  number of `Location`s, none included.

### Session 4 — 2026-12-09

- **A tag is a name from one table, never an FQN.** Taken first of the open questions of the format, since
  the others depend on it. Gained: one lookup, an unknown tag reported as missing from the table rather
  than as a class not found or a class without a companion; reflection reached only through the table's
  values, in one place; a collision of two domains' names settled once, in the table; and no backticks,
  which a tag with the dots of an FQN needs in Psi. This closes the question of FQN tags in Psi. Cost: one
  line in `stages` for a stage nobody has named, which matters for trying things out and hardly for
  writing pipelines.
- **"Only from `stages`" was too narrow as proposed.** Read literally it made `@identity` need an entry of
  its own, or every application include core's table. So what is settled is one table and one namespace;
  what the table is assembled from stays open and replaces the question of where the domain modules'
  alias tables go (§9).
- **Lazy resolution.** Only the tags a pipeline uses are resolved, each once (§6). Rejected: resolving every
  entry of the table up front, which reports a bad FQN even when unused, but lets a domain's table naming a
  class absent from the classpath — an optional dependency, spark on 3.9 — break every pipeline.
- **Builders need not receive the table**, only a decoder of pipelines that holds it; noted under the
  `StageBuilder` signature (§9), not decided.
- **The table stays at `xi.stages`**, flat. Considered: `xi.meta.stages`, setting what the pipeline is read
  with apart from `pipeline` itself. Not now: `stages` would be all of `meta`, and an extra level that
  groups nothing; presets under it would cost `$xi.meta.presets.strict*` at every use. If something else of
  the kind appears, `meta` is made then and `stages` moved into it — cheap before a release, a breaking change
  to configs and domain resources after one.
- **The table is `xi.stages` alone**, with no table in code. Rejected: `xi.stages` over tables the modules
  bring in code — two mechanisms, and a collision between two code tables settled somewhere the config
  cannot reach. The cost first seen, that every application would have to `#include` core's resource or get
  "no tag `identity`", is not one: each module ships a `reference.psi`, which Psi's `standard()` and
  `withReferences(…)` read from the class path on their own, through the context classloader. What it
  exposes instead: references merge in class-path order, which nothing fixes, so two modules naming one tag
  is arbitrary and invisible to xi (§9).
- **The pipeline is built whole before it runs; a dry run is the build alone** (§4). The aim: a mistake of
  configuration fails before a Spark job starts. Consequences taken with it: **builders have no side
  effects**, or a dry run would need the environment; and what only the data shows, a missing column, still
  fails at run time.
- **An unknown field in `xi` is an error.** Rejected: ignoring it, which lets `pipline` pass a dry run.
  With it, **the fields of `xi` are core's alone**, a module's `reference.psi` setting only `xi.stages`, since
  references from many modules write into the one `xi` and a field the core in use does not know would fail
  every application. Strictness inside a stage's cfg is the builders', left open (§9).
- **Runtime types are `h8io.reflect` 0.2.2, not izumi** (§7). reflect 0.1.0 dropped izumi for macros of its
  own, written for xi's needs; with it the question of session 3 is answered. Measured on 2.13.18 and 3.9.0
  alike, every case session 3 found wrong now comes out as the compiler says: `Int`, `AnyVal`, `Any`, a
  universal trait and a value class are not `<: AnyRef`; `Null` is not `<:` `Int`, `AnyVal`, a value class or
  `Nothing`, and is `<: String`; inside arguments `Box[Int] <: Box[AnyRef]` and `Box[Null] <: Box[Int]` are
  `false`, `Box[String] <: Box[AnyRef]` `true`; `Stage[AnyRef, Int, Nothing] <: Stage[Int, Int, Nothing]` is
  `false` and with `Any` for `AnyRef` `true`. The taking-apart §7 needs is `KindN.unapply`, through the base
  type: `Kind1[Option]` takes `Some[Int]` apart into `Int`, and nothing out of `List[Int]`; `Swap` through
  `Kind2[Tuple2]`, a `List[Int]` built at run time `<: Seq[Any]`. Left open: `Type` is not `Serializable`
  (§9). Not measured: `DataFrame`, which would have pulled Spark in.
- **Presets live outside `xi`.** Rejected: `xi.presets`, which a strict `xi` would have to allow as a field
  xi never reads, and which costs `$xi.presets.strict*` at every use.
- **An error about a tag points at the tag** (§8), through cfg 0.8.0, where a node's tag is an object with
  a name and a `Location` of its own. Why: after a merge the tag and the value can come from different
  sources, and a graft brings a tag written in `presets` into `pipeline`; the node's location would point at
  neither. Asked of cfg and done there, not worked around in xi; released in cfg 0.8.0, where `Tag` is a
  case class with the location in its equality, so xi compares tags by `name`.
- **How `xi.stages` merges is left to Psi.** A later source redefining a tag, and two modules' references
  naming one tag in an order the class path does not fix, are both merges done before xi sees the tree, and
  the tree keeps no trace of them. xi does nothing about either; whether Psi should is Psi's question.

### Session 5 — 2026-12-09

The pipeline decoder of core, written: `Xi`, `StageBuilder`, `Pipelines`, `StageSpec`, `XiError`.

- **Errors accumulate in cats' `ValidatedNec`.** Rejected: a small type of xi's own — more code to write and
  cover, for no gain over what was on the classpath already.
- **`StageBuilder` has no type parameter; `E` is passed to `apply` as a `Type`, like the input.** Proposed
  first: `StageBuilder[E]` declaring `error: Type[E]`, checked against the pipeline's. It breaks for builders
  that nest — `And` has no `E` of its own, its branches decide it — and `Identity` has none. With `E` passed
  in, the object found by reflection is a plain `StageBuilder`, no unchecked cast; a builder of a fixed
  error type extends `StageBuilder.Raising[R]`, which checks and casts in one place.
- **A builder gets `Pipelines`**, which holds the table, not the table itself.
- **No cast at the seam of a chain**: the compiler checks it, the next stage being built on the type the
  previous one reported (§7). §7's "keep the check and the cast together" stays for the builders that cast.
- **Tags are resolved for the whole chain before building it**, and building stops at the first stage that
  fails, its output type being unknown (§7).
- **The checks of `xi` run alongside the pipeline**: a misspelt `pipline` is reported with the missing
  `pipeline` it causes, not alone.
- **A tag on `xi`, on `stages` or on an entry is an error**, `StrayTag`, at the tag: strict like unknown
  fields. A tagged sequence is a stage whose cfg is the sequence, not a chain.
- **Builders are top-level objects.** `Class.forName` takes binary names, so a builder nested in an object
  (`a.Outer.Inner`, binary `a.Outer$Inner$`) is not found by its FQN; reported as not on the class path.
- **Tests load real Psi configs** (cfg-psi, test scope), not mocked nodes, so tag locations are real.

### Session 6 — 2026-12-11

The first builder of a stage: `identity`, with core's `reference.psi`.

- **`h8io.xi.core.std.Identity`**, mirroring stages' `h8io.stages.std.Identity`, so that `cycles.Loop` and
  `operators.And` get `h8io.xi.core.cycles` and `h8io.xi.core.operators`. Rejected: all of core's builders in
  one package, and `h8io.xi.core.Identity` beside `Xi`. The FQN is what a config writes in `xi.stages`, so it
  was chosen to last.
- **No parameters means a node with nothing in it**: a null or an empty scalar, the spellings of Psi and YAML
  (§5), or an empty map or sequence, `{}` and `[]`. Proposed first: the null and the empty scalar alone, an
  empty container an error; the user accepted empty containers too, since they carry nothing either — an
  injected preset with no fields leaves one behind. `@identity 5`, `@identity { x: 1 }` and `@identity [1]` are
  `XiError.Invalid` on the node. Rejected: ignoring the cfg, which lets `@identity { x: 1 }` pass — what the
  open question on unknown fields (§9) is about. That question stays open: identity has no fields to check.
- **It raises nothing**, so it is a plain `StageBuilder` returning `StageSpec[I, I, Nothing]`, which fits any
  error type by covariance; not `Raising[Nothing]`, whose check could never fail.
- **core ships `reference.psi`** with `xi.stages { identity: h8io.xi.core.std.Identity }`; a test loads a
  config through `Psi.withReferences` and builds `@identity` with no entry of its own.

### Session 7 — 2026-12-24

Builders for the stages of `std` and `cats`, a first draft: what follows is what the code does, proposed and not
yet agreed with the user.

- **Tags**: `coalesce`, `complete`, `const`, `countdown`, `dead-end`, `global-soft-deadline`, `scan`, `swap`; `ior`,
  `ior-left`, `ior-right`, `valid`, `invalid`. `StatusInstances` of stages' cats is not a stage.
- **The projections nested in stages' `IOr` and `Validated` get top-level builders**, `IOrLeft`, `IOrRight`,
  `ValidatedValid` and `ValidatedInvalid`: a nested object is not found by its FQN (session 5).
- **The package `h8io.xi.core.cats`**, mirroring stages, hides the library's `cats` from code in the package
  `h8io.xi.core`, which imports it as `_root_.cats`; so must code that imports `h8io.xi.core.*` above it, as with
  `h8io.stages.*` already.
- **`StageBuilder.Parameterless`** holds identity's rule for no parameters (session 6), for every such builder. Its
  message no longer names the stage: "the stage takes no parameters", after the path.
- **`coalesce` takes the wider of the two types**, and unrelated ones are an error. Rejected: `Any` as their common
  type, which moves the mistake to a later stage. reflect computes no least upper bound.
- **`dead-end` yields `Nothing`**, on which `KindN.unapply` gives the least arguments, so `swap` after it builds.
- **`countdown` takes a positive number only.** Rejected: following the stage's factory, which makes a `DeadEnd` of
  zero and less, and so a pipeline that silently yields nothing out of a mistake.
- **`scan` takes its pipeline in a field, `op`**, built on `(T, T)` and yielding a subtype of `T`; a node has one tag,
  so `@scan @sum null` cannot be written, and `ior` takes `left` and `right`.

### Session 8 — 2026-12-25

core split in three: core, util and lib.

- **lib (`xi-lib`) mirrors stages-lib and stages-cats with builders**, in `h8io.xi.lib.std`, `h8io.xi.lib.cats` and,
  later, `cycles`, `operators` and `projections`, and ships the `reference.psi` that was core's. So the FQNs of
  sessions 6 and 7, `h8io.xi.core.std.Identity` and the like, are gone before anything was published. One module for
  both, since cats-core is a dependency of core anyway. Rejected: keeping the packages under `h8io.xi.core` in
  another jar, which would make the FQNs in configs misleading.
- **core is the minimum for reading a config and building a pipeline**, with no builder and no tag of its own. It
  still depends on stages-lib, for `std.Identity`, the empty pipeline; rejected: an identity stage of xi's own, to
  depend on stages-core alone.
- **util (`xi-util`) holds what helps write a builder**: `Fields` and `Binary`, private to core before, and
  `Parameterless` and `Raising`, which were nested in `StageBuilder`. The user's reason: `Fields` is of use to
  libraries like spark. Rejected: making it public in core, which does not use it. The rule against util becoming a
  heap: only what helps write a `StageBuilder`.
- **`Raising` is kept though no builder uses it yet**, only a fixture: stages with an error type of their own will.
- **spark depends on util, not on lib**: an application adds lib for the tags of stages itself.
- **An unknown field in a stage's cfg is an error by convention** (§9), with `Fields` for it.
- **core's package no longer hides cats**: `_root_.cats` (session 7) is needed only by code in, or importing all of,
  `h8io.xi.lib`.
- **Tests**: `BuilderTest` is util's, the fixtures `inc`, `show` and the rest core's; util and lib see them through
  `test->test`. core's own tests cannot use util, which would make a cycle of projects. Considered for later: a
  published testkit, as stages has, for builders outside xi.

### Session 9 — 2026-12-25

Builders for the cycles, the operators and the projections of stages-lib, added at the user's ask. The choices below
are what the code does, proposed and not yet agreed with the user.

- **Tags**: `loop`, `repeat`, `reduce`, `fold`; `and`, `iand`, `or`, `lift`, `safe`, `keep-last-output`,
  `complete-if-none`, `complete-if-some`, `local-soft-deadline`; `either-left`, `either-right`, `tuple2-left`,
  `tuple2-right`, `unlift`. The nested projections get top-level builders, as in session 7. Not mirrored: `base`,
  which holds no finished stages, and `operators.Identity`, a decoration that does nothing and whose tag would be
  `identity`'s.
- **A stage whose only parameter is a pipeline takes it as its cfg, a sequence**: `@loop [ @step null, @check null ]`,
  as session 3 already wrote `@loop []`. One stage is a sequence as well, `@lift [ @step null ]`, a node having one
  tag. Rejected: a field, `@loop { stage: … }`, more to write for nothing. It took `Pipelines.chain` in core (§7):
  the sequence carries the stage's own tag, so `Pipelines.apply` on it never ends.
- **With other parameters it is a map**, the pipeline in `stage`: `@reduce { stage: …, op: … }`, `@fold` alike,
  `@local-soft-deadline { duration: 30s, stage: … }`; the two branches are `left` and `right`, as for `ior`.
- **`fold` takes the type of its total from the input**, `(R, I)`, and `op` has to yield an `R`; `reduce` takes it
  from what `stage` yields.
- **`safe` raises `Either[Throwable, E]`**, so the pipeline has to allow a `Left` of any `Throwable`, and an error if
  not. The `E` its own pipeline is allowed is what the outer one allows in a `Right`; under a supertype of `Either`,
  `Any` say, it is `Any`, since whatever comes in a `Right` fits.
- **`local-soft-deadline` takes a positive duration**, as `global-soft-deadline` does. Its time starts at the first
  run, so the open question on the start (§9) is not its.
- **util gains** `Wrapper` and `Branches`, for the two shapes of cfg above, and `Widen`, which keeps the check of an
  output type and its cast in one place.
- **A cycle that never completes is not reported**, `@repeat []` as `@loop []` (session 3).
