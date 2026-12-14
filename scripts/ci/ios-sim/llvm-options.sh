#!/bin/bash

set -euo pipefail

llvm=$(brew --prefix llvm@19)/bin
llc="$1/llc-apple-a7"

cat > "$llc" <<EOF
#!/bin/bash
args=()
for arg in "\$@"; do
  case "\$arg" in
    -mcpu=*|-mattr=*) ;;
    *) args+=("\$arg") ;;
  esac
done
exec $llvm/llc "\${args[@]}" -mcpu=apple-a7
EOF
chmod +x "$llc"
"$llc" --version >&2

cat <<EOF
package *
    ghc-options: -fllvm -dno-llvm-mangler -pgmlo$llvm/opt -pgmlc$llc -pgmlas$llvm/clang
EOF
