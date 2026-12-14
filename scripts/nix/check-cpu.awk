function report() { if (!ghc) for (i = 1; i <= n; i++) { print words[i]; found++ } n = 0 }
/file format/ { report(); file = $1; macho = /mach-o/; checked = !macho; ghc = 0 }
/^MH_MAGIC/ { checked = / SUBSECTIONS_VIA_SYMBOLS/ }
/^[^ \t].*:$/ { symbol = $NF; ghc = ghc || (macho && symbol ~ /_info\$def>:$/) }
checked && /<unknown>/ && symbol !~ /^<__aarch64_/ { words[++n] = file " " symbol " " $0 }
END { report(); if (found) { print found " instructions beyond the minimum CPU"; exit 1 } }
