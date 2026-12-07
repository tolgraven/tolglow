.PHONY: help init

help: ## List targets
	@grep -E '^[a-z-]+:.*## ' $(MAKEFILE_LIST) | sed 's/:.*## /\t/'

init: ## First-clone setup: submodules, pinned toolchains, npm deps, Xcode check (TARGET=one step, see bin/init)
	@bin/init $(TARGET)
