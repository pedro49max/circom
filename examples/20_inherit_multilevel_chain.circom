pragma circom 2.0.0;

// Test 6: Multi-level hierarchy (Main -> Middle -> Leaf -> Middle -> Main)
template Leaf() {
    signal input in;
    signal output out;

    // Expected: in in [2, 4], out in [4, 8]
    out <== in * 2;
}

template Middle() {
    signal input in;
    signal output out;

    component leaf = Leaf();
    // Expected: in in [1, 3], leaf.in in [2, 4]
    leaf.in <== in + 1;

    // Expected: leaf.out in [4, 8], out in [5, 9]
    out <== leaf.out + 1;
}

template Main() {
    signal input a;
    signal output res;

    component mid = Middle();
    mid.in <-- (a == 0) ? 1 : 3; // [1, 3]

    // Expected: mid.out in [5, 9], res in [6, 10]
    res <== mid.out + 1;
}

component main = Main();
