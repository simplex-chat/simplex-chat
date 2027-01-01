#!/bin/bash

set -euo pipefail

cd "$(dirname "$0")/../.."
out=${RUNNER_TEMP:-$(mktemp -d)}/chat_model_test
cc -g -O1 -pthread -fsanitize=thread tests/cbits/chat_model_test.c -o "$out"
"$out"
