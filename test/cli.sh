#!/bin/sh
set -eu
ulimit -v 524288
actual=$(mktemp)
trap 'rm -f "$actual"' EXIT

run() {
    prlimit --as=536870912:536870912 -- timeout -k 1s 4s ./syfco "$@"
}

for spec in amba_finite simple_finite lilydemo11 shift robot_grid detector load_balancer; do
    case "$spec" in
        *_finite) writer=ltlxba-fin ;;
        *)        writer=ltlxba ;;
    esac
    run "test/$spec.tlsf" -f "$writer" > "$actual"
    diff -u "test/$spec.res" "$actual"
done

check() {
    semantics=$1 formula=$2
    shift 2
    echo "$semantics | $formula | $*"
    run -in -m fully "$@" <<EOF
INFO { TITLE: "simplify" DESCRIPTION: "" SEMANTICS: $semantics TARGET: Mealy }
MAIN { OUTPUTS { x; y; } GUARANTEES { $formula; } }
EOF
}

{
    check Mealy '!(!x <-> y)' -f ltl
    check Mealy 'x S (O y)' -f ltl
    check Finite,Mealy 'F (X x)' -f ltlxba-fin
    check Mealy '!(x U y)' -f ltl -nnf -nr
    check Mealy '!(x U y)' -f ltl -nnf -nr -nw
    check Mealy '!(x W y)' -f ltl -nnf -nr
    check Finite,Mealy '!(x U y)' -f ltlxba-fin -nnf -nr -ng
    check Mealy '!(x U y)' -f ltlxba-fin -nnf -nr -ng
    check Mealy '!(x U y)' -f rabinizer -nnf -ng
    check Mealy '!(x U y)' -f bosy -nnf -nr -ng
    check Finite,Mealy '!(x U y)' -f ltlxba-fin -nnf -nr
    check Mealy '!(x U (X y))' -f bosy -nnf -nr -pxi
    check Mealy '!(x U false)' -f bosy -nnf -nr -nf
    check Mealy 'G x' -f ltl -nr -ng
    check Mealy 'G x' -f bosy -ng
    check Mealy 'G x' -f bosy -nnf -nr -ng
    check Finite,Mealy 'G x' -f ltlxba-fin -nnf -nr -ng
    check Mealy '!(x U false)' -f rabinizer -nnf -ng
    check Mealy '!(x U x)' -f rabinizer -nnf -ng
    check Mealy '!(true U true)' -f rabinizer -nnf -ng
    check Mealy '!(false U y)' -f rabinizer -nnf -ng
    check Mealy '!(x U (x || y))' -f rabinizer -nnf -ng
    check Mealy '!(x U (y || (x || y)))' -f rabinizer -nnf -ng
    check Mealy 'x U (x U y)' -f ltl
    check Finite,Mealy '!(x U !!(x U y))' -f ltlxba-fin -nnf -nr -ng
    check Mealy 'x W (x W y)' -f ltl
} > "$actual"
diff -u test/simplify.res "$actual"
