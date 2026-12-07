.PHONY: help init

help: ## List targets
	@grep -E '^[a-z-]+:.*## ' $(MAKEFILE_LIST) | sed 's/:.*## /\t/'

init: ## First-clone setup: submodules, repo-local GraalVM JDK, npm deps (TARGET=submodules|graalvm|js for one)
	@bin/init $(TARGET)
