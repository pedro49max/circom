pragma circom 2.0.0;

// Test 4: Non-"out" output names and multiple inputs/outputs
template MultiIO() {
    signal input x;
    signal input y;
    signal output sum;
    signal output is_eq;

    // Expected: x in [1, 3], y in [2, 4]
    // sum in [3, 7], is_eq in [0, 1]
    sum <== x + y;
    is_eq <-- (x == y);
}

template Main() {
    signal input a;
    signal input b;
    signal output out_sum;
    signal output out_eq;

    component m = MultiIO();
    m.x <-- (a == 0) ? 1 : 3;
    m.y <-- (b == 0) ? 2 : 4;

    // Expected: out_sum in [3, 7], out_eq in [0, 1]
    out_sum <== m.sum;
    out_eq <== m.is_eq;
}

component main = Main();
