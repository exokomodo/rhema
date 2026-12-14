SBCL ?= sbcl
SBCL_FLAGS ?=
CL_REGISTRY = $(CURDIR)//:$(CL_SOURCE_REGISTRY)

.PHONY: test mcp check

test:
	CL_SOURCE_REGISTRY="$(CL_REGISTRY)" $(SBCL) --noinform $(SBCL_FLAGS) --non-interactive \
		--eval '(require :asdf)' \
		--eval '(asdf:test-system :rhema)'

mcp:
	@CL_SOURCE_REGISTRY="$(CL_REGISTRY)" $(SBCL) --noinform $(SBCL_FLAGS) --disable-debugger \
		--eval '(require :asdf)' \
		--eval '(let ((*standard-output* *error-output*) (*trace-output* *error-output*) (*compile-verbose* nil) (*load-verbose* nil)) (asdf:load-system :rhema :verbose nil) (asdf:load-system :rhema/dron :verbose nil) (asdf:load-system :rhema/obsidian :verbose nil))' \
		--eval '(rhema:run-mcp-stdio)' \
		--quit

check:
	CL_SOURCE_REGISTRY="$(CL_REGISTRY)" $(SBCL) --noinform $(SBCL_FLAGS) --non-interactive \
		--eval '(require :asdf)' \
		--eval '(asdf:load-system :rhema :force t)' \
		--eval '(asdf:load-system :rhema/dron :force t)' \
		--eval '(asdf:load-system :rhema/obsidian :force t)' \
		--eval '(asdf:load-system :rhema/clython :force t)' \
		--eval '(asdf:test-system :rhema)'
	@echo "=== Running stdio MCP smoke check ==="
	@TOOLS_OUT="$$(printf '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2024-11-05","capabilities":{},"clientInfo":{"name":"ci","version":"0.1.0"}}}\n{"jsonrpc":"2.0","method":"notifications/initialized"}\n{"jsonrpc":"2.0","id":2,"method":"tools/list"}\n' | $(MAKE) --no-print-directory mcp 2>/dev/null)" && \
		printf '%s\n' "$$TOOLS_OUT" | grep -q '"rhema_export_obsidian"' && \
		printf '%s\n' "$$TOOLS_OUT" | grep -q '"rhema_import_obsidian"' && \
		printf '%s\n' "$$TOOLS_OUT" | grep -q '"rhema_save_dron"' && \
		printf '%s\n' "$$TOOLS_OUT" | grep -q '"rhema_load_dron"'
	@echo "=== All checks passed ==="
