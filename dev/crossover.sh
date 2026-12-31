#!/usr/bin/env bash
# Where does a short-lived cljw process beat a cold JVM?
#
# Both arms run the SAME kernel source over the same body N times, timed by the
# shell around the whole process so startup is inside the number. The JVM pays
# ~1.6s to boot and then scans in microseconds; cljw boots in ~0.14s and then
# scans ~750x slower. There is therefore a crossover in N, and this script finds
# it rather than asserting it.
#
# Checksum discipline: every run must print "checksum N". A run that prints
# anything else did not do the work and its timing is discarded — an earlier
# measurement of this kernel was meaningless because an unsupported host-interop
# parse silently produced zero iterations.
set -uo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
repo="$(dirname "$here")"
cljw="${HIVE_CLJW_BIN:-$HOME/PP/ClojureWasm/zig-out/bin/cljw}"
body="${1:-$repo/src/hive_shape/parse/balance.clj}"
reps="${REPS:-3}"

[ -x "$cljw" ] || { echo "no cljw at $cljw" >&2; exit 2; }

# Best-of-N wall time for a command, or "FAIL" when the checksum is wrong.
best_of() {
  local want="$1"; shift
  local best="" out rc s e w
  for _ in $(seq "$reps"); do
    s=$(date +%s.%N)
    out="$("$@" 2>/dev/null)"; rc=$?
    e=$(date +%s.%N)
    [ $rc -eq 0 ] || return 1
    [ "$out" = "checksum $want" ] || { echo "FAIL(got:$out)"; return 0; }
    w=$(echo "$e - $s" | bc)
    if [ -z "$best" ] || [ "$(echo "$w < $best" | bc)" = "1" ]; then best="$w"; fi
  done
  printf '%.3f' "$best"
}

printf '%-8s %-12s %-12s %s\n' N cljw-s jvm-s winner
for n in 1 5 20 100 300 1000; do
  c=$(best_of "$n" "$cljw" -cp "$repo/src:$repo/dev" -m hive-shape.kernel.bench "$body" "$n")
  j=$(best_of "$n" bash -c "cd '$repo' && clojure -Sdeps '{:paths [\"src\" \"dev\"]}' -M -e '(require (quote [hive-shape.kernel.bench :as b])) (println \"checksum\" (b/run (slurp \"$body\") $n))'")
  if [[ "$c" == FAIL* || "$j" == FAIL* ]]; then w="-"
  elif [ "$(echo "$c < $j" | bc)" = "1" ]; then w=cljw
  else w=jvm; fi
  printf '%-8s %-12s %-12s %s\n' "$n" "$c" "$j" "$w"
done
