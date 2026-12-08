pragma circom 2.0.0;

// Test 1: Basic Father -> Child input propagation
template Child() {
    signal input in;
    signal output out;

    // Without inheritance: in is [0, prime), out is [0, prime)
    // With inheritance:    in is [2, 5],     out is [3, 6]
    out <== in + 1;
}

template Main() {
    signal input a;
    signal output res;

    component c = Child();
    c.in <-- (a == 0) ? 2 : 5; // c.in bounds: [2, 5]
    res <== c.out;
}

component main = Main();
