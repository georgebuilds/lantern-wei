.PHONY: tree\:bootstrap tree\:teardown

# Worktree lifecycle. The Orca wiring lives in the gitignored orca.yaml.
tree\:bootstrap:
	./scripts/orca-setup.sh

tree\:teardown:
	./scripts/orca-archive.sh
