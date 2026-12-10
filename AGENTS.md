# lantern-wei: contributor notes

The [knowledge bundle](docs/knowledge/index.md) holds the design decisions. Update the affected concept in the same change as the code.

## Checks

```sh
dune build @all @install @fmt @check
dune build @doc
dune runtest
./scripts/check-package-boundaries.sh
CAMAVEL_ROOT=/path/to/camavel ./scripts/check-overlay.sh
opam lint *.opam overlays/wei_camavel/*.opam
knp --root docs/knowledge validate --strict --check-links-from AGENTS.md
PATH="$HOME/.foundry/bin:$PATH" dune exec packages/wei_eio/test/test_anvil.exe
```

## Worktrees

- New worktree: `make tree:bootstrap`. It installs the package dependencies in the shared OCaml 5.5 switch, enables the Dune cache, and warms the build.
- Teardown: `make tree:teardown`. It removes worktree-local build outputs and preserves the shared switch and cache.
- Orca reads the gitignored `orca.yaml` for the same hooks.

## Rules

- Keep `wei` pure. Follow the [package boundaries](docs/knowledge/package-boundaries.md).
- Give every library module an explicit `.mli` file.
- Do not edit generated `.opam` files. Edit `dune-project` and run `dune build`.
- Keep planning notes in `.notes/`, which git ignores.
