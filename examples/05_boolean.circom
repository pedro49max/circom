pragma circom 2.0.0;

template BooleanExample() {
    // Unconstrained inputs: [0, prime)
    signal input a;
    signal input b;

    signal output out_lt;
    signal output out_lte;
    signal output out_gt;
    signal output out_gte;
    signal output out_eq;
    signal output out_neq;
    signal output out_or;
    signal output out_and;

    // Boolean infix operations: all produce [0, 1]
    out_lt  <-- a < b;
    out_lte <-- a <= b;
    out_gt  <-- a > b;
    out_gte <-- a >= b;
    out_eq  <-- a == b;
    out_neq <-- a != b;
    out_or  <-- out_lt || out_eq;
    out_and <-- out_gt && out_neq;
}

component main = BooleanExample();
