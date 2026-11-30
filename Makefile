PROJECT = rebar3_lfe
ROOT_DIR = $(shell pwd)

.PHONY: all compile clean check test coverage benchmarks smoke-tests test-format-e2e ci

all: compile

compile:
	@rebar3 compile

clean:
	@rm -rf _build rebar.lock ebin test/*.beam

check: clean
	@rebar3 compile
	@rebar3 xref
	@rebar3 dialyzer
	@rebar3 as test proper -c
	@rebar3 as test ct
	@rebar3 as test cover -v

test: clean
	@rebar3 as test ct
	-@rebar3 as test proper -c

coverage: clean
	@rebar3 as test do ct, cover -v

benchmarks: compile
	@rebar3 shell --eval "r3lfe_benchmarks:run_all(), init:stop()."

# Quality checks
xref:
	@rebar3 xref

dialyzer:
	@rebar3 dialyzer

quality: xref dialyzer

# CI/CD helper
ci: clean compile quality test coverage

# Publish to hex.pm
publish: clean
	@echo "\nPublishing to hex.pm ...\n"
	@rebar3 hex publish package

setup:
	@echo "setup is retired; use make test-templates" >&2
	@false

test-templates:
	@bash test/e2e/template_e2e.sh all

test-new:
	@bash test/e2e/template_e2e.sh list

test-new-lfe-lib:
	@bash test/e2e/template_e2e.sh lib

test-new-lfe-main:
	@bash test/e2e/template_e2e.sh main

test-new-lfe-app:
	@bash test/e2e/template_e2e.sh app

test-new-lfe-escript:
	@bash test/e2e/template_e2e.sh escript

test-new-lfe-release:
	@bash test/e2e/template_e2e.sh release

test-versions-cmd:
	@bash test/e2e/template_e2e.sh versions

test-clean-cmd:
	@bash test/e2e/template_e2e.sh clean

test-format-e2e:
	@bash test/e2e/template_e2e.sh format

smoke-tests: test-templates

.PHONY: test-templates test-new-lfe-lib test-new-lfe-main test-new-lfe-app \
	 test-new-lfe-escript test-new-lfe-release test-versions-cmd test-clean-cmd setup
