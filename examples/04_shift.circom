pragma circom 2.0.0;

template ShiftExample() {
    signal input in0;
    signal input in1;

    // Establish tight input bounds:
    // x0 in [2, 4], shift in [1, 2]
    signal x0;
    signal shift;
    x0 <-- (in0 == 0) ? 2 : 4;
    shift <-- (in1 == 0) ? 1 : 2;

    signal output out_shl;
    signal output out_shr;

    // Shift infix operations
    out_shl <-- x0 << shift; // Expected bounds: [2 * 2^1, 4 * 2^2] = [4, 16]
    out_shr <-- x0 >> shift; // Expected bounds: [0, 4]
}

component main = ShiftExample();
