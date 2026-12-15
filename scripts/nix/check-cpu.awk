function hex(s,  i, v) { for (i = 1; i <= length(s); i++) v = v * 16 + index("0123456789abcdef", substr(s, i, 1)) - 1; return v }
function word(address) { address = hex(substr(address, 1, length(address) - 1)); return address - address % 4 }
function skip(from, to) { for (; from < to; from += 4) unmarked[from] = 1 }
function report() { for (i = 1; i <= n; i++) { print words[i]; found++ } n = 0 }
BEGIN {
  while (map && (getline < map) > 0)
    if ($5 ~ /:\(\.text/) { start = hex($1); open = 1 }
    else if (open && $5 ~ /^\$[adt](\.[0-9]+)?$/) { skip(start, hex($1)); open = 0 }
}
FNR == 1 { pass++ }
/file format/ { if (pass == 2) report(); files[pass]++; file = $1; macho = /mach-o/; checked = !macho; ghc = 0; stub = 0; symbol = "" }
/^MH_MAGIC/ { checked = / SUBSECTIONS_VIA_SYMBOLS/ }
/^Disassembly of section/ { symbol = "" }
/^[0-9a-f]+ <.*>:$/ {
  symbol = $NF
  if (macho && (symbol ~ /\$def>:$/ || symbol ~ /_info>:$/ && (ghc || !checked))) { ghc = 1; stub = 0; n = 0 }
  else if (ghc && symbol !~ /^<l[0-9]+>:$/) stub = 1
}
pass == 1 && /<unknown>/ { undecoded[files[1], $1] = 1 }
pass == 2 && (stub || checked && !ghc) && /<unknown>/ && !((files[2], $1) in undecoded) && !(word($1) in unmarked) && symbol !~ /^<(__aarch64_|blst_sha256_block_armv8>)|\$def>:$/ { words[++n] = file " " symbol " " $0 }
END {
  report()
  if (!files[2] || files[1] != files[2]) { print "disassembly incomplete: " files[1] + 0 " and " files[2] + 0 " files"; exit 1 }
  if (found) { print found " instructions beyond the minimum CPU"; exit 1 }
}
