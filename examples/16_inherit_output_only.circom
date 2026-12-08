pragma circom 2.0.0;

// Test 2: Basic Child -> Father output propagation
template Child() {
    signal input in;   // Unconstrained: [0, prime)
    signal output out;

    // Even with unconstrained input, Child knows out is boolean [0, 1]
    out <-- (in == 0);
}

template Main() {
    signal input a;
    signal output res;

    component c = Child();
    c.in <== a;

    // Expected: c.out is [0, 1], so res is [10, 11]
    res <== c.out + 10;
}

component main = Main();
