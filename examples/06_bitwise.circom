pragma circom 2.0.0;

template BitwiseExample() {
    signal input in0;
    signal input in1;

    // Establish tight input bounds:
    // x0 in [0, 5] via modulus, x1 in [2, 3] via ternary switch
    signal x0;
    signal x1;
    x0 <-- in0 % 5;
    x1 <-- (in1 == 0) ? 2 : 3;

    signal output out_or;
    signal output out_and;
    signal output out_xor;

    // Bitwise infix operations
    out_or  <-- x0 | x1; // Expected bounds: [max(0, 2), 5 + 3] = [2, 8]
    out_and <-- x0 & x1; // Expected bounds: [0, min(5, 3)] = [0, 3]
    out_xor <-- x0 ^ x1; // Expected bounds: [0, 5 + 3] = [0, 8]
}

component main = BitwiseExample();
