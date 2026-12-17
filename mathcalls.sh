#!/bin/bash
#=====================================================================
# mathcalls.sh: report which math library each math call in a UFS
# executable goes to, using only the executable (no build directory).
#
# Usage:  mathcalls.sh <executable> [-v]
#   -v   verbose: also list every function that calls math, with the
#        math symbols it calls (long)
#
# Checks:
#   1. Link fix: do standard-name scalar math functions (pow, exp, sinf,
#      csqrt, ...) resolve to glibc (@GLIBC) or to Intel libimf?
#   2. Shared math libraries the executable needs (libimf, libsvml, libm)
#   3. Counts of math call sites by family:
#        std     standard names (pow, sinf, ...), resolved per check 1
#        libm    __libm_*   Intel-only names, always Intel libimf
#        bwr     __bwr_*    Intel bitwise-reproducible scalar routines
#        svml    __svml_*   SVML, split into _br (bitwise reproducible)
#                           and other variants
#   4. Functions that mix families (e.g. std + __libm_*). With the link
#      fix, std goes to glibc and __libm_* to libimf, so these functions
#      can give layout-dependent answers (the conus13km_decomp problem).
#
# Needs: objdump, readelf, ldd (binutils), awk. The executable must not
# be stripped (function names needed for check 4). objdump on a large
# UFS executable takes a minute or two.
#=====================================================================
set -u
exe=${1:?usage: mathcalls.sh <executable> [-v]}
verbose=0
[ "${2:-}" = "-v" ] && verbose=1
[ -f "$exe" ] || { echo "no such file: $exe"; exit 1; }

# Standard math names to look for (scalar and complex, single/double)
std='pow|powf|exp|expf|log|logf|log10|log10f|sqrt|sqrtf|sin|sinf|cos|cosf|tan|tanf|sincos|sincosf|asin|asinf|acos|acosf|atan|atanf|atan2|atan2f|sinh|sinhf|cosh|coshf|tanh|tanhf|exp2|exp2f|expm1|expm1f|log1p|log1pf|cbrt|cbrtf|hypot|hypotf|erf|erff|erfc|erfcf|csqrt|csqrtf|clog|clogf|cexp|cexpf|cpow|cpowf|cabs|cabsf'

echo "== Executable: $exe"
echo
echo "== 1. Where standard-name math resolves (link fix check)"
echo "   @GLIBC = glibc libm (link fix in effect); no version tag = Intel libimf or static"
readelf --dyn-syms -W "$exe" | awk -v re="^(${std})(@.*)?$" '
  $7=="UND" { n=$8; base=n; sub(/@.*/,"",base); if (base ~ re) print "   " n }' | sort -u
echo
echo "== 2. Shared math libraries needed"
ldd "$exe" 2>/dev/null | grep -E 'libimf|libsvml|libm\.so|libintlc' | sed 's/^/   /'
echo
echo "== 3/4. Math call sites by function (objdump; this takes a while)"
tmp=$(mktemp)
objdump -d --no-show-raw-insn "$exe" 2>/dev/null | awk -v std="^(${std})$" '
  # function header:  0000000000401000 <name>:
  /^[0-9a-f]+ <.*>:$/ { fn=$2; sub(/^</,"",fn); sub(/>:$/,"",fn); next }
  # skip calls made inside the math libraries themselves (statically
  # linked SVML/libimf internals), so only application code is counted
  fn ~ /^(__svml_|__libm_|__bwr_|__intel_|__libirc_)/ { next }
  /\t((addr32|notrack|bnd|data16|rex[.a-zA-Z]*) +)*(call|jmp)[a-z]* / {
    if (match($0, /<[^>]+>/)) {
      t=substr($0, RSTART+1, RLENGTH-2)
      sub(/@plt$/,"",t); sub(/\+0x[0-9a-f]+$/,"",t)
      fam=""
      if (t ~ /^__svml_/)      fam = (t ~ /_br/) ? "svml_br" : "svml"
      else if (t ~ /^__bwr_/)  fam="bwr"
      else if (t ~ /^__libm_/) fam="libm"
      else if (t ~ std)        fam="std"
      if (fam != "") print fn "\t" fam "\t" t
    }
  }' > "$tmp"

echo "   call sites by family:"
cut -f2 "$tmp" | sort | uniq -c | sed 's/^/     /'
echo
echo "   distinct targets by family:"
for fam in std libm bwr svml_br svml; do
  list=$(awk -F'\t' -v f=$fam '$2==f{print $3}' "$tmp" | sort -u | tr '\n' ' ')
  [ -n "$list" ] && echo "     $fam: $list"
done
echo
echo "   functions mixing std with an Intel-only family (libm/bwr/svml):"
awk -F'\t' '{ f[$1]=f[$1] " " $2 }
  END { for (k in f) {
          s=f[k]; hasstd=(s ~ / std/); hasint=(s ~ / (libm|bwr|svml)/)
          if (hasstd && hasint) print k } }' "$tmp" | sort > "${tmp}.mix"
nmix=$(wc -l < "${tmp}.mix")
echo "     count: $nmix"
if [ "$nmix" -gt 0 ]; then
  while read -r fn; do
    t=$(awk -F'\t' -v f="$fn" '$1==f{print $3}' "$tmp" | sort -u | tr '\n' ' ')
    echo "     $fn: $t"
  done < "${tmp}.mix" | head -60
  [ "$nmix" -gt 60 ] && echo "     ... ($nmix total; rerun with -v for all functions)"
fi

#---------------------------------------------------------------------
# Plain-language summary
#---------------------------------------------------------------------
nglibc=$(readelf --dyn-syms -W "$exe" | awk -v re="^(${std})@GLIBC" '$7=="UND" && $8 ~ re' | wc -l)
nstd_und=$(readelf --dyn-syms -W "$exe" | awk -v re="^(${std})(@.*)?$" '$7=="UND" && $8 ~ re' | wc -l)
nbr=$(awk -F'\t' '$2=="svml_br"' "$tmp" | wc -l)
nsvml=$(awk -F'\t' '$2=="svml"' "$tmp" | wc -l)
# mixing functions in UFS-built code: drop prebuilt ESMF and idealized test cases
ufsmix=$(grep -vE '^(esmf_|_ZN5ESMCI|_Z8orderit2|_Z9convert3D|inside_a_polygon|test_cases_)' "${tmp}.mix")
nufsmix=$(printf '%s' "$ufsmix" | grep -c . )

echo
echo "== SUMMARY"
if [ "$nstd_und" -gt 0 ] && [ "$nglibc" -eq "$nstd_und" ]; then
  echo "   Link fix:                     YES (standard math names come from glibc)"
  linkfix=1
else
  echo "   Link fix:                     NO  (standard math names come from Intel libimf)"
  linkfix=0
fi
if [ "$nbr" -gt 0 ]; then
  echo "   Reproducible SVML flags:      YES ($nbr calls to _br routines)"
else
  echo "   Reproducible SVML flags:      NO  (no _br routines called)"
fi
echo "   Other SVML calls (non-_br):   $nsvml"
if [ "$nsvml" -gt 0 ]; then
  # names without an ISA suffix (e.g. __svml_sin2) pick an implementation at run time
  sfx=$(awk -F'\t' '$2=="svml"{print $3}' "$tmp" | awk '{ if (match($0,/_(ha_)?(e9|l9|z0|h8|ex)$/)) print substr($0,RSTART); else print "(run-time dispatch)" }' | sort | uniq -c | tr -s ' ' | tr '\n' ',' | sed 's/,$//')
  echo "     variants (count suffix):    $sfx"
  echo "     (more than one variant, or any _ha, means the same function can come from"
  echo "      different implementations: the cause of the earlier dycore layout failures)"
fi
if [ $linkfix -eq 1 ] && [ "$nbr" -eq 0 ] && [ "$nufsmix" -gt 0 ]; then
  echo "   Layout-reproducibility risk:  YES - link fix without the SVML flags; $nufsmix UFS"
  echo "                                 functions use glibc and Intel math for the same"
  echo "                                 kind of call (the conus13km_decomp pattern), e.g.:"
  printf '%s\n' "$ufsmix" | head -5 | sed 's/^/                                   /'
elif [ $linkfix -eq 1 ] && [ "$nufsmix" -gt 0 ]; then
  echo "   Layout-reproducibility risk:  CHECK - $nufsmix UFS functions still mix libraries"
elif [ $linkfix -eq 0 ]; then
  echo "   Layout-reproducibility risk:  low - without the link fix all scalar math is Intel's"
else
  echo "   Layout-reproducibility risk:  low - no UFS function mixes libraries"
fi
if [ "$nsvml" -gt 0 ]; then
  nvar=$(awk -F'\t' '$2=="svml"{print $3}' "$tmp" | grep -oE '_(ha_)?(e9|l9|z0|h8|ex)$' | sort -u | wc -l)
  if [ "$nvar" -eq 0 ]; then
    echo "   SVML-variant risk:            low - only run-time-dispatched SVML (one implementation"
    echo "                                 chosen per machine); typical of prebuilt libraries"
  elif [ "$nvar" -gt 1 ]; then
    echo "   SVML-variant risk:            YES - plain SVML in $nvar variants (see above)"
  else
    echo "   SVML-variant risk:            low - plain SVML, one variant only (2026.1-style);"
    echo "                                 not confirmed by a layout test in the model"
  fi
fi
echo "   (ESMF, idealized test_cases and other prebuilt-library functions are left out of"
echo "    the risk check; UFS build flags cannot change them)"

if [ $verbose -eq 1 ]; then
  echo
  echo "== verbose: every function calling math"
  awk -F'\t' '{ k=$1; t[k]=t[k] " " $3 } END { for (k in t) print k ":" t[k] }' "$tmp" | sort
fi
rm -f "$tmp" "${tmp}.mix"
