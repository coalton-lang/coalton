LISP_CACHE ?= $(HOME)/.cache/common-lisp
SBCL_BIN=sbcl
SBCL=$(SBCL_BIN) --noinform --no-userinit --no-sysinit --non-interactive
QUICKLISP_HOME=$(HOME)/quicklisp
QUICKLISP_SETUP=$(QUICKLISP_HOME)/setup.lisp
REPO_ROOT=$(abspath $(CURDIR))
LOCAL_SOURCE_REGISTRY=$(REPO_ROOT)//
ASDF=$(SBCL) --eval '(require :asdf)' \
	--eval '(asdf:initialize-source-registry (list :source-registry (list :tree (uiop:getcwd)) :inherit-configuration))'
QUICKLISP=$(ASDF) --load "$(QUICKLISP_SETUP)"
DEPENDENCY_AUDIT_OUTPUT ?= dependency-audit.png
DEPENDENCY_AUDIT_ALL_OUTPUT ?= dependency-audit-all.png
DEPENDENCY_AUDIT_SYSTEMS ?= coalton
TEST_FORMS=--eval '(asdf:test-system "coalton/tests")' \
	--eval '(asdf:load-system "small-coalton-programs")'

.PHONY: test test-release test-safe
test:
	$(ASDF) $(TEST_FORMS)

.PHONY: fetch-dependencies
fetch-dependencies:
	$(QUICKLISP) --load scripts/fetch-dependencies.lisp \
		--eval '(cl-user::fetch-dependencies "coalton/tests" "small-coalton-programs" "coalton-raytrace")'

test-safe:
	$(ASDF) \
		--eval "(sb-ext:restrict-compiler-policy 'safety 3)" \
		$(TEST_FORMS)

# Run all tests in Release mode

test-release:
	env COALTON_ENV=release $(ASDF) $(TEST_FORMS)

.PHONY: ziggurat-tables
ziggurat-tables:
	$(ASDF) \
		--eval '(asdf:load-system "coalton/xmath")' \
		--load scripts/generate-ziggurat-tables.lisp

.PHONY: docs
docs:
	$(ASDF) \
		--eval '(asdf:load-system "coalton/doc")' \
		--eval "(coalton/doc:write-stdlib-documentation-to-file \"docs/reference.md\")"

.PHONY: web-docs
web-docs:
	$(ASDF) \
		--eval '(asdf:load-system "coalton/doc")' \
		--eval '(asdf:load-system "coalton/graphics")' \
		--eval "(coalton/doc:write-stdlib-documentation-to-file \"../coalton-website/content/reference.md\" :backend :hugo :revision \"main\")"

.PHONY: dependency-audit
dependency-audit:
	@set -e; \
		tmp_dot="$$(mktemp -t coalton-dependency-audit.XXXXXX.dot)"; \
		trap 'rm -f "$$tmp_dot"' EXIT INT TERM; \
		env CL_SOURCE_REGISTRY="$(LOCAL_SOURCE_REGISTRY)" \
			QUICKLISP_HOME="$(QUICKLISP_HOME)" \
			XDG_CACHE_HOME="/tmp/coalton-dependency-audit-cache" \
			scripts/dependency-audit.lisp \
			$(DEPENDENCY_AUDIT_SYSTEMS) > "$$tmp_dot"; \
		dot -Tpng "$$tmp_dot" -o "$(abspath $(DEPENDENCY_AUDIT_OUTPUT))"; \
		echo "wrote $(abspath $(DEPENDENCY_AUDIT_OUTPUT))"

.PHONY: dependency-audit-all
dependency-audit-all:
	@set -e; \
		tmp_dot="$$(mktemp -t coalton-dependency-audit-all.XXXXXX.dot)"; \
		trap 'rm -f "$$tmp_dot"' EXIT INT TERM; \
		env CL_SOURCE_REGISTRY="$(LOCAL_SOURCE_REGISTRY)" \
			QUICKLISP_HOME="$(QUICKLISP_HOME)" \
			XDG_CACHE_HOME="/tmp/coalton-dependency-audit-cache" \
			scripts/dependency-audit.lisp \
			--all-local > "$$tmp_dot"; \
		dot -Tpng "$$tmp_dot" -o "$(abspath $(DEPENDENCY_AUDIT_ALL_OUTPUT))"; \
		echo "wrote $(abspath $(DEPENDENCY_AUDIT_ALL_OUTPUT))"


.PHONY: parser-coverage
parser-coverage:
	mkdir coverage-report || true
	$(ASDF) \
		--eval "(require :sb-cover)" \
		--eval "(declaim (optimize sb-cover:store-coverage-data))" \
		--eval '(asdf:test-system "coalton" :force (list "coalton" "coalton/tests"))' \
		--eval "(sb-cover:report \
	              \"coverage-report/\" \
	              :if-matches (lambda (pathname) \
                                (string= (directory-namestring pathname) \
                                         (directory-namestring (merge-pathnames \"src/parser/\" (asdf:system-source-directory \"coalton\"))))))"
	open coverage-report/cover-index.html


###############################################################################
# MINE -- TUI IDE
###############################################################################
.PHONY: mine
mine:
	$(MAKE) -C mine mine

###############################################################################
# CLEAN
###############################################################################
.PHONY: clean-quicklisp clean-cache cleanall

clean-quicklisp:
	@echo "Cleaning up old projects in Quicklisp"
	$(QUICKLISP) \
             --eval '(ql-dist:clean (ql-dist:dist "quicklisp"))'

clean-cache:
	@echo "Deleting $(LISP_CACHE)"
	rm -rf "$(LISP_CACHE)"

cleanall: clean-cache clean-quicklisp
	@echo "All cleaned and reindexed."
