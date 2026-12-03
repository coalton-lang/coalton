SBCL ?= sbcl
SBCL_DYNAMIC_SPACE_SIZE ?= 4096
FRACTAL_CACHE_HOME ?= /tmp/coalton-fractal-release-cache
COALTON_ENV := release
COALTON_DISABLE_SPECIALIZATION := 0

.PHONY: run

run:
	env XDG_CACHE_HOME="$(FRACTAL_CACHE_HOME)" \
		COALTON_ENV="$(COALTON_ENV)" \
		COALTON_DISABLE_SPECIALIZATION="$(COALTON_DISABLE_SPECIALIZATION)" \
		$(SBCL) --dynamic-space-size "$(SBCL_DYNAMIC_SPACE_SIZE)" \
		--noinform --no-userinit --no-sysinit \
		--eval '(require :asdf)' \
		--eval '(asdf:initialize-source-registry (list :source-registry (list :tree (truename "../../")) :inherit-configuration))' \
		--eval '(asdf:load-system "fractal")' \
		--eval '(fractal:main)' \
		--quit
