#!/bin/sh
# Differential fuzzer for clause indexing.
# usage: run.sh YAP_BINARY FIRST_SEED LAST_SEED
# gen.py <seed> writes a Prolog program with random facts (atoms, ints, bigints,
# floats, structures, lists, variables), asserts/retracts/erases, and queries
# whose expected answers are computed by a Python model; the program prints
# "mismatch(...)" for wrong answers and "finished" at the end.
yap=$1; here=$(cd "$(dirname "$0")" && pwd); tmp=$(mktemp -d)
for s in $(seq "$2" "$3"); do
  python3 "$here/gen.py" "$s" > "$tmp/t$s.pl"
  o=$(timeout 60 "$yap" -l "$tmp/t$s.pl" </dev/null 2>&1); rc=$?
  m=$(printf '%s\n' "$o" | grep -c '^mismatch'); f=$(printf '%s\n' "$o" | grep -c '^finished')
  [ $rc -ne 0 -o $m -ne 0 -o $f -ne 1 ] && echo "seed $s rc=$rc mismatches=$m finished=$f"
done
echo "seeds $2-$3 done"; rm -rf "$tmp"
