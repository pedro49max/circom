pragma circom 2.0.0;

template PowerModulusExample() {
    signal input x0; // Unconstrained: [0, prime)
    signal input in1;

    // Establish tight bound for divisor/exponent: x1 in [2, 5]
    signal x1;
    x1 <-- (in1 == 0) ? 2 : 5;

    signal output out_mod;
    signal output out_pow;

    // Power and modulus infix operations
    out_mod <-- x0 % x1;  // Expected bounds: [0, 5]
    out_pow <-- x1 ** 3;  // Expected bounds: [0, prime)
}

component main = PowerModulusExample();
