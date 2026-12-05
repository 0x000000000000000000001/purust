#!/usr/bin/env bash

# Compatibility entry point for running all selected fixtures after a failure.
exec "$(dirname "$0")/test" --keep-going "$@"
