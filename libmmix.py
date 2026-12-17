#!/usr/bin/env python3
"""
List the functions that compute math with more than one library under the
UFS link fix (standard libm names -> glibc, everything else -> Intel).

Library classes of a math call:
  std       standard libm name (sin, cosf, pow, exp, ...): glibc under the link fix
  libimf    __libm_* (Intel scalar, libimf)
  bwr       __bwr_*  (Intel bitwise-reproducible scalar, -fimf-arch-consistency)
  svml[V]   __svml_* without _br, one class per variant V, e.g.
              svml[l9]        AVX2 (__svml_expf8_l9, __svml_expf8_mask_l9, __svml_expf1_l9)
              svml[e9]        AVX
              svml[z0]        AVX-512
              svml[ha_l9]     high-accuracy AVX2 (__svml_expf1_ha_l9)
              svml[dispatch]  no variant suffix (__svml_sin2): SVML picks the
                              implementation at run time, one per machine
            The vector, scalar and masked forms of one variant are the same
            class. Different variants of the same function can give different
            last bits, so a function using two variants is a SPLIT (the
            cause of the dycore layout failures with plain -fimf-use-svml and
            oneAPI 2025.x: _ha_l9 scalar, _l9 vector, _e9 masked).
  svml_br   __svml_*_br* (Intel bitwise-reproducible, -fimf-use-svml + arch-consistency);
            one class for all ISAs, since _br results are the same on every ISA
  intpow    integer powers (__powr*, __powi?f2); reported, not counted as a mix
  exact     operations whose correctly computed result is exact, so every library
            gives the same bits: ceil, floor, round, trunc, rint, fmod,
            remainder, fabs, copysign, fmin, fmax, ldexp/scalbn, modf, frexp,
            Intel __libm_f_pow2i (2.0**n) and SVML integer div/rem helpers,
            under any library name; reported, never counted as a mix or split

Flags per function:
  SPLIT     the SAME math function in the same precision is computed with two
            library classes in one function, e.g. __libm_sse2_sincos in one
            loop part and plain sin/cos in another (sincos counts as both sin
            and cos). If the split
            follows loop structure (main loop vs remainder), results can depend
            on the domain decomposition (conus13km_decomp on Gaea C6). This is
            the actual layout hazard.
  MIXED     __libm_* together with any standard libm call (any functions)
  SVML+STD  __svml_* together with any standard libm call (any functions)

A SPLIT line names the two classes, e.g. "split exp (float): svml[e9], svml[l9]"
or "split sin (double): libimf, std".

A function listed under MIXED or SVML+STD but not SPLIT uses different
libraries for different math functions; that is not by itself a layout hazard.

Inputs:
  executables   objdump -d; calls through the GOT (call *...(%rip)) are
                resolved from the dynamic relocations (objdump -R)
  .o / .a files objdump -dr; every call is named by its relocation, including
                GOT-indirect calls. Preferred: exact per-component assignment
                (by build directory) and shows what the compiler emitted.

Function names are the Fortran/C symbols; OpenMP outlined regions show up as
separate functions (names containing .DIR.OMP).

usage:
  python3 libmmix.py FILE [FILE ...] [--combine LABEL] [--filter REGEX]
                     [--all] [--verbose]

  --combine LABEL  report all inputs together under LABEL (e.g. all .o files
                   of one component) instead of one report per input
  --filter REGEX   only functions whose name matches REGEX (re.search), e.g.
                   '^(mom_|regrid_|ppm_)' on an executable
  --all            also list functions with math calls that are not flagged
  --verbose        print each listed function's math calls with counts

examples:
  # one component from a build directory
  python3 libmmix.py --combine MOM6 $(find build -path '*MOM6*' -name '*.o')
  python3 libmmix.py --combine CICE6 $(find build -path '*CICE*' -name '*.o')
  # an executable (as before)
  python3 libmmix.py $RUNDIR_ROOT/*/fv3.exe
"""
import argparse
import re
import subprocess
from collections import Counter, defaultdict

# standard libm names (double, float and long-double/complex forms)
STD_BASE = ["sin", "cos", "tan", "asin", "acos", "atan", "atan2", "sinh", "cosh", "tanh",
            "exp", "exp2", "exp10", "expm1", "log", "log10", "log2", "log1p", "pow", "sqrt",
            "cbrt", "hypot", "erf", "erfc", "sincos", "csqrt", "clog", "cexp", "cpow", "cabs"]

# name -> ((function, ...), precision); sincos computes both sin and cos, so
# it counts for both (sincos via Intel + cos via glibc is a split of cos)
FAMILY = {}
for _b in STD_BASE:
    _fams = ("sin", "cos") if _b == "sincos" else (_b,)
    FAMILY[_b] = (_fams, "double")
    FAMILY[_b + "f"] = (_fams, "float")
    FAMILY[_b + "l"] = (_fams, "long double")
STD = set(FAMILY)

# exact operations (any library); see the class list in the docstring
EXACT_BASE = ["ceil", "floor", "round", "trunc", "rint", "nearbyint", "lround", "llround",
              "lrint", "llrint", "fmod", "remainder", "remquo", "fabs", "copysign",
              "fmin", "fmax", "ldexp", "scalbn", "scalbln", "modf", "frexp", "ilogb", "logb"]
EXACT = set()
for _b in EXACT_BASE:
    EXACT.update({_b, _b + "f", _b + "l"})
EXACT_BY_LENGTH = sorted(EXACT, key=len, reverse=True)
# Intel-only exact routines and SVML integer division/remainder helpers
EXACT_INTEL_RE = re.compile(r"^__libm_\w*pow2i\w*$|^__svml_[iu]\w*(div|rem)\w*$")


def is_exact(name):
    """True for an exact operation under any library name: fmod, __svml_floor1,
    __libm_sse2_ceil, __bwr_round, __libm_f_pow2i, __svml_idiv4, ..."""
    if name in EXACT or EXACT_INTEL_RE.match(name):
        return True
    for prefix in ("__svml_", "__libm_", "__bwr_"):
        if name.startswith(prefix):
            head = INTEL_ISA.sub("", name[len(prefix):]).split("_")[0]   # e.g. floor1, roundf8
            return any(head.startswith(e) and head[len(e):].isdigit() or head == e
                       for e in EXACT_BY_LENGTH)
    return False
# longest first, so that atan2f1 matches atan2f and not atan
STD_BY_LENGTH = sorted(STD, key=len, reverse=True)

# ISA prefixes in Intel scalar names, e.g. __libm_sse2_sincos
INTEL_ISA = re.compile(r"^(?:sse2|sse4|avx|avx2|avx512|mic|e7|ex)_")

# SVML name parts after the function head (e.g. expf8_mask_ha_l9):
# accuracy tags and ISA tags; anything else (mask, ...) is ignored
SVML_ACCURACY = {"ha", "ep", "la"}
SVML_ISA_RE = re.compile(r"^(?:[a-z]\d|ex)$")      # e9, l9, z0, h8, ex, ...


def svml_variant(rest):
    """'expf8_mask_ha_l9' -> 'ha_l9'; 'expf8_l9' -> 'l9'; 'sin2' -> 'dispatch'."""
    parts = rest.split("_")[1:]
    acc = [t for t in parts if t in SVML_ACCURACY]
    isa = [t for t in parts if SVML_ISA_RE.match(t)]
    if not isa:
        return "dispatch" if not acc else "_".join(acc) + "_dispatch"
    return "_".join(acc + isa[-1:])

FUNC_RE = re.compile(r"^[0-9a-f]+ <(.+)>:$")
LIBRARY_INTERNAL = re.compile(r"^(?:__svml_|__libm_|__bwr_|__intel_|__libirc_)")
FILE_RE = re.compile(r"^(\S.*):\s+file format ")
CALL_RE = re.compile(r"\s(?:call|jmp)\S*\s")
TARGET_RE = re.compile(r"<([^>+]+)(?:\+0x[0-9a-f]+)?>")
GOT_RE = re.compile(r"\*0x[0-9a-f]+\(%rip\)\s+#\s*([0-9a-f]+)")
RELOC_RE = re.compile(r"^\s+[0-9a-f]+: R_X86_64_\S+\s+(\S+)")


def clean(name):
    """sinf@plt -> sinf; sin@@GLIBC_2.2.5 -> sin; sin-0x4 -> sin"""
    name = name.split("@")[0]
    return re.sub(r"[-+]0x[0-9a-f]+$", "", name)


def classify(name):
    """Return (library class, (family, precision) or None), or None if not math."""
    if is_exact(name):
        return "exact", None
    if name in STD:
        return "std", FAMILY[name]
    if re.match(r"^__powr\w+$|^__powi[sdxt]f2$", name):
        return "intpow", None
    if name.startswith("__libm_") or name.startswith("__bwr_"):
        cls = "libimf" if name.startswith("__libm_") else "bwr"
        base = INTEL_ISA.sub("", name.split("_", 3)[-1] if name.startswith("__libm_")
                             else name[len("__bwr_"):])
        # drop any trailing _suffix (e.g. _a, _br)
        base = base.split("_")[0] if base not in FAMILY else base
        return cls, FAMILY.get(base)
    if name.startswith("__svml_"):
        rest = name[len("__svml_"):]
        cls = "svml_br" if "_br" in name else "svml[" + svml_variant(rest) + "]"
        head = rest.split("_")[0]                            # e.g. sinf8, atan2f1
        for std in STD_BY_LENGTH:
            if head.startswith(std) and head[len(std):].isdigit():
                return cls, FAMILY[std]
        return cls, None
    return None


def dynamic_got(path):
    """GOT address -> symbol for an executable/shared object (objdump -R)."""
    got = {}
    proc = subprocess.run(["objdump", "-R", path], capture_output=True, text=True,
                          errors="replace")
    for line in proc.stdout.splitlines():
        parts = line.split()
        if len(parts) >= 3 and re.fullmatch(r"[0-9a-f]+", parts[0]):
            got[int(parts[0], 16)] = clean(parts[2])
    return got


def is_object(path):
    return path.endswith(".o") or path.endswith(".a")


def scan(path, calls, where):
    """Add {function: Counter(math call name -> count)} of one input to calls;
    where[function] = object file the function is in."""
    obj = is_object(path)
    got = {} if obj else dynamic_got(path)
    cmd = ["objdump", "-dr" if obj else "-d", "--no-show-raw-insn", path]
    proc = subprocess.Popen(cmd, stdout=subprocess.PIPE, text=True, errors="replace")
    func, member, pending = None, path, False

    def add(name):
        name = clean(name)
        if classify(name) is not None:
            calls[func][name] += 1
            where.setdefault(func, member)

    for line in proc.stdout:
        m = FILE_RE.match(line)
        if m:
            member = m.group(1)
            continue
        m = FUNC_RE.match(line)
        if m:
            # PLT stubs (sin@plt) and the math libraries' own code (statically
            # linked SVML/libimf internals calling each other) are not of interest
            name = m.group(1)
            func = None if ("@plt" in name or LIBRARY_INTERNAL.match(name)) else name
            pending = False
            continue
        if func is None:
            continue
        if obj:
            # the call line shows a placeholder target; the next line (a
            # relocation) names the real callee
            if pending:
                pending = False
                r = RELOC_RE.match(line)
                if r:
                    add(r.group(1))
                    continue
            if CALL_RE.search(line):
                pending = True
            continue
        if not CALL_RE.search(line):
            continue
        g = GOT_RE.search(line)
        if g and int(g.group(1), 16) in got:
            add(got[int(g.group(1), 16)])
            continue
        t = TARGET_RE.search(line)
        if t:
            add(t.group(1))
    proc.wait()
    if proc.returncode != 0:
        raise SystemExit(f"objdump failed on {path}")


def analyze(cnt):
    """Return (flags, split families) for one function's Counter of calls."""
    classes = defaultdict(set)              # (family, precision) -> classes
    present = set()
    for name in cnt:
        cls, fam = classify(name)
        present.add(cls)
        if fam is not None and cls != "intpow":
            fams, prec = fam
            for f in fams:
                classes[(f, prec)].add(cls)
    split = sorted(f for f, c in classes.items() if len(c) > 1)
    flags = []
    if split:
        flags.append("SPLIT")
    if "libimf" in present and "std" in present:
        flags.append("MIXED")
    if any(c.startswith("svml") for c in present) and "std" in present:
        flags.append("SVML+STD")
    return flags, split


def report(label, calls, where, a):
    if a.filter:
        rx = re.compile(a.filter)
        calls = {f: c for f, c in calls.items() if rx.search(f)}

    sites = Counter()
    for cnt in calls.values():
        for name, k in cnt.items():
            sites[classify(name)[0]] += k

    results = []
    nflag = Counter()
    for func, cnt in sorted(calls.items()):
        flags, split = analyze(cnt)
        for f in flags:
            nflag[f] += 1
        if flags or a.all:
            results.append((func, cnt, flags, split))

    print(f"\n=== {label}")
    print(f"   functions with math calls: {len(calls)}; "
          f"SPLIT: {nflag['SPLIT']}; MIXED (__libm_* + std): {nflag['MIXED']}; "
          f"SVML+STD: {nflag['SVML+STD']}")
    variants = sorted(c for c in sites if c.startswith("svml["))
    nsvml = sum(sites[c] for c in variants)
    print("   call sites by class: " + ", ".join(
        [f"{c} {sites[c]}" for c in ("std", "libimf", "bwr")] + [f"svml {nsvml}"] +
        [f"{c} {sites[c]}" for c in ("svml_br", "intpow", "exact")]))
    if variants:
        print("   svml variants: " + ", ".join(f"{c[5:-1]} {sites[c]}" for c in variants) +
              ("   <- more than one variant: check SPLIT functions" if len(variants) > 1 else ""))
    # SPLIT first: those are the candidates for a layout hazard
    results.sort(key=lambda r: ("SPLIT" not in r[2], r[0]))
    for func, cnt, flags, split in results:
        tag = "+".join(flags) if flags else "-"
        src = f"  ({where[func]})" if where.get(func) and where[func] != label else ""
        print(f"   [{tag}] {func}{src}")
        for fam, prec in split:
            names = sorted(n for n in cnt if classify(n)[1] is not None
                           and fam in classify(n)[1][0] and classify(n)[1][1] == prec)
            kinds = sorted({classify(n)[0] for n in names})
            print(f"       split {fam} ({prec}): {', '.join(kinds)}  <- {', '.join(names)}")
        by_cls = defaultdict(list)
        for n in cnt:
            by_cls[classify(n)[0]].append(n)
        order = (["libimf", "bwr"] + sorted(c for c in by_cls if c.startswith("svml[")) +
                 ["svml_br", "std", "intpow", "exact"])
        for c in order:
            if by_cls[c]:
                print(f"       {c:14}: {', '.join(sorted(by_cls[c]))}")
        if a.verbose:
            print("       counts  : " + ", ".join(f"{n} x{k}" for n, k in sorted(cnt.items())))


def main():
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument("files", nargs="+")
    p.add_argument("--combine", metavar="LABEL")
    p.add_argument("--filter", metavar="REGEX")
    p.add_argument("--all", action="store_true")
    p.add_argument("--verbose", action="store_true")
    a = p.parse_args()

    if a.combine:
        calls, where = defaultdict(Counter), {}
        for f in a.files:
            scan(f, calls, where)
        report(a.combine, calls, where, a)
    else:
        for f in a.files:
            calls, where = defaultdict(Counter), {}
            scan(f, calls, where)
            report(f, calls, where, a)


if __name__ == "__main__":
    main()
