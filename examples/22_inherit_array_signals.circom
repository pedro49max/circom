pragma circom 2.0.0;

// Test 8: Array signals passed into and returned from a child template
template ChildArray() {
    signal input in[2];
    signal output out[2];

    // Expected: in in [0, 7], out in [1, 8]
    out[0] <== in[0] + 1;
    out[1] <== in[1] + 1;
}

template Main() {
    signal input a;
    signal input b;
    signal output res;

    component c = ChildArray();
    c.in[0] <-- a % 5;           // [0, 5]
    c.in[1] <-- (b == 0) ? 2 : 7; // [2, 7] -> merged c.in is [0, 7]

    // Expected: c.out in [1, 8], res in [2, 16]
    res <== c.out[0] + c.out[1];
}

component main = Main();
