# AI Agent Guidelines for Chimney

## Project overview

Chimney generates type-safe transformations (`Transformer`, `PartialTransformer`), patching (`Patcher`) and
bidirectional conversions (`Codec`, `Iso`) at compile time. Chimney 2.x targets Scala 2.13 and Scala 3, on the JVM,
Scala.js and Scala Native. Its macros are written once, against [Hearth](https://github.com/kubuszok/hearth).

- `chimney/src/main/scala` holds the shared sources: the public API, `dsl`, `partial`, `integrations`, and
  `internal/compiletime` (the derivation engine). `scala-2` and `scala-3` hold only the thin platform-specific
  macro entry points and DSL glue.
- Every macro entry point is a Hearth `@CrossMacro` def calling a shared `@CrossMacroBundle` trait: the DSL builders
  call `internal/compiletime/dsl/*Macros` (thin typed wrappers over `DslMacros`, the DSL value passed as `this`), the
  companions' `derive` and the DSL's `transform`/`build*`/`patch` call `derivation.transformer.TransformerMacros` /
  `derivation.patcher.PatcherMacros`. Their per-version parts are the `DerivationPlatform`,
  `TransformerDerivationPlatform` and `PatcherDerivationPlatform` mixins. The DSL classes stay per-version files only
  because their selector types differ (`To => T` vs `ChimneySelector ?=> To => T`). `-Ymacro-annotations` is
  required on 2.13 (main sources only: in tests it breaks local case classes that shadow others).
- `chimney-cats` and `chimney-protobufs` are the published integration modules. The other `chimney-*` modules are
  test-only: Java collections, macro settings, macro extensions and Scala 2.13/3 "sandwich" tests.
- User documentation is in `docs/docs/*.md` (MkDocs, published at <https://chimney.readthedocs.io/>). `docs/docs/llms.txt`
  is its condensed overview for LLMs.
- [CONTRIBUTING.md](CONTRIBUTING.md) covers contributing, testing snapshots and the release checklist.
  [DESIGN.md](DESIGN.md) and the "Under the hood" docs page explain the architecture.

## Build

- The build uses **sbt 2**. Prefer `sbt --client` so an sbt server is reused between commands.
- The project matrix generates the project names (run `projects` for the full list). A plain name is Scala 3 on the
  JVM (`chimney`, `chimneyCats`). The `2_13` suffix marks Scala 2.13, and `JS` / `Native` mark the other platforms
  (`chimney2_13`, `chimneyJS`, `chimneyNative2_13`).
- `dev.properties` (`ide.scala`, `ide.platform`) chooses which cell the IDE imports. Do not commit changes to it.
- The CI aliases are `ci-jvm-3`, `ci-jvm-2_13`, `ci-js-3`, `ci-js-2_13`, `ci-native-3` and `ci-native-2_13`.
  `publish-local-for-tests` publishes the JVM artifacts that the doc snippet tests use (see CONTRIBUTING.md).
- Plain `test` can be a cache hit. sbt 2 caches compilation and test results, so `clean` does not force macro
  re-expansion, and `test` skips suites whose bytecode did not change. When testing a macro change, a Hearth or
  Kindlings version bump, or a macro extension, use `<project>/testFull`. Before you trust a pass, check that the log
  says `compiling N Scala sources`.
- If compilation fails with nonsense ("value dsl is not a member of io.scalaland.chimney", cyclic imports), check
  `target/out` for dangling symlinks into the sbt cache (`find target/out -type l ! -exec test -e {} \; -print`).
  To fix it, `rm -rf target/out` and run once with a fresh cache:
  `sbt "set Global / localCacheDirectory := file(\"/some/tmp/sbt-cache\")" "<project>/testFull"`.
- Format with scalafmt (`scalafmtAll` in sbt, or the `scalafmt` CLI). CI runs `scalafmt --check`.

## Conventions

- Put a regression test for every bug fix in `IssuesSpec` (or `IssuesScala3Spec` when the problem only exists
  on Scala 3).
- New flags and modifiers need the test matrix described in CONTRIBUTING.md: default setting (including failing
  compilation), in-place derivation, implicit `TransformerConfiguration`, and overriding the implicit configuration.
- New features need Scaladoc linked to the MkDocs page, and a section in the MkDocs documentation.
- Run tests for both Scala 2.13 and Scala 3: the two macro backends behave differently.
- Binary compatibility is checked with MiMa against the versions in `mimaPreviousArtifacts`.
- Chimney depends on Hearth and Kindlings releases (`project/BuildVersions.scala`). A release is blocked while any
  dependency is a SNAPSHOT (`checkNoSnapshotDependencies`). Test new Hearth or Kindlings snapshots on a branch, and move
  to their releases before releasing Chimney.

## Agent skills

This repository enables three Claude Code plugins in `.claude/settings.json`:

- `hearth@kubuszok` and `kindlings@kubuszok`, from [kubuszok/agent-skills](https://github.com/kubuszok/agent-skills),
  for writing Chimney's macros with Hearth.
- `chimney@scalaland`, from [scalalandio/agent-skills](https://github.com/scalalandio/agent-skills): the skills for
  people who **use** Chimney. A local clone usually sits next to this repository (`../scalaland-agent-skills`).

If a Hearth or Kindlings skill is wrong, fix it in `kubuszok/agent-skills`, not here.

The `chimney` skills describe the last **released** Chimney version (`metadata.library-version`). On `master` an API,
a default or a workaround they mention may already have changed, so check the sources before relying on them.

### Keeping the docs and the `chimney` skills in sync

Users learn Chimney from three sources, and all three must say the same thing:

1. the MkDocs documentation (`docs/docs/*.md`, including `llms.txt`);
2. Scaladoc on the public API;
3. the `chimney` plugin skills (`plugins/chimney/skills/chimney-*/` in scalalandio/agent-skills). The plugin's
   `README.md` maps each skill to the topics it covers.

Any change to how users use Chimney must update the documentation in the same PR. That includes:

- new or changed APIs, DSL methods, flags or `-Xmacro-settings`;
- changed defaults, behaviour or error messages;
- newly supported types or integrations;
- a new gotcha, or a fixed bug that the skills tell users to work around.

Skills are updated differently, because they must not describe behaviour users cannot get yet:

- **Every PR with user-visible changes** gets an `## agent-skills` section in its description. The section says which
  skills need which change, or "none: <reason>".
- **After such a PR merges**, apply that section to the running draft PR in scalalandio/agent-skills: branch
  `chimney-next`, titled `chimney: next release (merge after release)`.
  - If the branch doesn't exist, create it from agent-skills `master` and open the draft PR.
  - Add one line per change to the draft PR body.
  - Mark fixed bugs `fixed after <last-tag>`, and don't bump versions yet.
  - Rebase the branch when agent-skills `master` moves.
  - Use a worktree; don't switch branches in a checkout another session may be using.
- **Remove obsolete advice.** A skill that recommends a workaround for a fixed bug, or an API that was replaced, is
  worse than a missing skill. Remove it or rewrite it in the same draft PR.
- **Fixes to skills that are wrong about an already released version** can go to agent-skills `master` directly.

When a skill contradicts the docs or the sources, the sources win: fix the skill, and fix the docs if they are wrong
too.

### On release

These steps are part of the release checklist in CONTRIBUTING.md:

1. Before tagging, inventory the user-visible changes since the last tag (`git log --oneline <last-tag>..origin/master`
   and the PRs' `## agent-skills` sections). Check that each one is applied on `chimney-next`, and verify every API,
   flag and default against the release commit.
2. On `chimney-next`:
   - Replace `fixed after <last-tag>` with `fixed in <version>`.
   - Set `metadata.library-version` to `<version>` in every `plugins/chimney/skills/*/SKILL.md`.
   - Set the plugin `version` in `plugins/chimney/.claude-plugin/plugin.json` and `.cursor-plugin/plugin.json`.
   - Update the version and the versioned docs links in `plugins/chimney/README.md` and the skills (`/en/<old>/` →
     `/en/<version>/`).
   - Run `python3 scripts/validate.py`.
   - Retitle the draft PR `chimney <version> (merge after release)`.
3. Once the release is on Maven Central and its docs are on Read the Docs, mark the PR ready and merge it.
