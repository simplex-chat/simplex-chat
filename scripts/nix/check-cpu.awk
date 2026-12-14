function report() { if (!ghc) for (i = 1; i <= n; i++) { print words[i]; found++ } n = 0 }
FNR == 1 { pass++ }
/file format/ { if (pass == 2) report(); files[pass]++; file = $1; macho = /mach-o/; checked = !macho; ghc = 0; symbol = "" }
/^MH_MAGIC/ { checked = / SUBSECTIONS_VIA_SYMBOLS/ }
/^[^ \t].*:$/ { symbol = $NF; ghc = ghc || (macho && symbol ~ /_info\$def>:$/) }
pass == 1 && /<unknown>/ { undecoded[files[1], $1] = 1 }
pass == 2 && checked && /<unknown>/ && !((files[2], $1) in undecoded) && symbol !~ /^<(__aarch64_|blst_sha256_block_armv8>)|\$def>:$/ { words[++n] = file " " symbol " " $0 }
END {
  report()
  if (!files[2] || files[1] != files[2]) { print "disassembly incomplete: " files[1] + 0 " and " files[2] + 0 " files"; exit 1 }
  if (found) { print found " instructions beyond the minimum CPU"; exit 1 }
}
