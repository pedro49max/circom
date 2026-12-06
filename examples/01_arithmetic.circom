pragma circom 2.0.0;

template ArithmeticExample() {
    signal input in0;
    signal input in1;

    // Establish tight input bounds:
    // x0 in [0, 5] via modulus, x1 in [2, 3] via ternary switch
    signal x0;
    signal x1;
    x0 <-- in0 % 5;
    x1 <-- (in1 == 0) ? 2 : 3;

    signal output out_add;
    signal output out_sub;
    signal output out_mul;

    // Arithmetic infix operations
    out_add <== x0 + x1; // Expected bounds: [2, 8]
    out_sub <== x0 - x1; // Expected bounds: [-3, 3] (or field-wrapped)
    out_mul <== x0 * x1; // Expected bounds: [0, 15]
}

component main = ArithmeticExample();
