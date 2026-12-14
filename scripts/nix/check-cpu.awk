/file format/ { file = $1; checked = !/mach-o/ }
/^MH_MAGIC/ { checked = / SUBSECTIONS_VIA_SYMBOLS/ }
/^[^ \t].*:$/ { symbol = $NF }
checked && /<unknown>/ && symbol !~ /^<__aarch64_/ { print file, symbol, $0; found++ }
END { if (found) { print found " instructions beyond the minimum CPU"; exit 1 } }
