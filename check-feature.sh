#!/usr/bin/env bash
# team-solve verdict for template-protocol (T0, 0.2.0 IR; brief: cl-stack
# docs/capabilities/template.md). Run from the checkout root. Dependencies come
# from GHCR through cl-repo; the test-op runs template-protocol/tests (Rove).
set -euo pipefail
cd "$(dirname -- "$0")"
exec cl-repo test --system template-protocol "$@"
