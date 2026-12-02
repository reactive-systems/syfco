Mealy | !(!x <-> y) | -f ltl
(! ((! (x)) <-> (y)))
Mealy | x S (O y) | -f ltl
((x) S (O (y)))
Finite,Mealy | F (X x) | -f ltlxba-fin
(F (X (x)))
Mealy | !(x U y) | -f ltl -nnf -nr
((! (y)) W ((! (x)) && (! (y))))
Mealy | !(x U y) | -f ltl -nnf -nr -nw
(((! (y)) U ((! (x)) && (! (y)))) || (G (! (y))))
Mealy | !(x W y) | -f ltl -nnf -nr
((! (y)) U ((! (x)) && (! (y))))
Finite,Mealy | !(x U y) | -f ltlxba-fin -nnf -nr -ng
((! (y)) U ((! (y)) && ((X (false)) || (! (x)))))
Mealy | !(x U y) | -f ltlxba-fin -nnf -nr -ng
(! ((x) U (y)))
Mealy | !(x U y) | -f rabinizer -nnf -ng
(! ((x) U (y)))
Mealy | !(x U y) | -f bosy -nnf -nr -ng
{"semantics": "mealy", "inputs": [], "outputs": ["y", "x"], "assumptions": [], "guarantees": ["(! ((x) U (y)))"] }

Finite,Mealy | !(x U y) | -f ltlxba-fin -nnf -nr
((! (y)) U ((! (y)) && ((X (false)) || (! (x)))))
Mealy | !(x U (X y)) | -f bosy -nnf -nr -pxi
{"semantics": "mealy", "inputs": [], "outputs": ["y", "x"], "assumptions": [], "guarantees": ["(((X (! (y))) U ((! (x)) && (X (! (y))))) || (X (G (! (y)))))"] }

Mealy | !(x U false) | -f bosy -nnf -nr -nf
{"semantics": "mealy", "inputs": [], "outputs": ["y", "x"], "assumptions": [], "guarantees": ["(true)"] }

Mealy | G x | -f ltl -nr -ng
(! ((true) U (! (x))))
Mealy | G x | -f bosy -ng
{"semantics": "mealy", "inputs": [], "outputs": ["y", "x"], "assumptions": [], "guarantees": ["((false) R (x))"] }

Mealy | G x | -f bosy -nnf -nr -ng
{"semantics": "mealy", "inputs": [], "outputs": ["y", "x"], "assumptions": [], "guarantees": ["(! ((true) U (! (x))))"] }

Finite,Mealy | G x | -f ltlxba-fin -nnf -nr -ng
((x) U ((X (false)) && (x)))
Mealy | !(x U false) | -f rabinizer -nnf -ng
(true)
Mealy | !(x U x) | -f rabinizer -nnf -ng
(! (x))
Mealy | !(true U true) | -f rabinizer -nnf -ng
(false)
Mealy | !(false U y) | -f rabinizer -nnf -ng
(! (y))
Mealy | !(x U (x || y)) | -f rabinizer -nnf -ng
((! (x)) & (! (y)))
Mealy | !(x U (y || (x || y))) | -f rabinizer -nnf -ng
((! (y)) & ((! (x)) & (! (y))))
Mealy | x U (x U y) | -f ltl
((x) U (y))
Finite,Mealy | !(x U !!(x U y)) | -f ltlxba-fin -nnf -nr -ng
((! (y)) U ((! (y)) && ((X (false)) || (! (x)))))
Mealy | x W (x W y) | -f ltl
((x) W (y))
