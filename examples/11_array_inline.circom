pragma circom 2.0.0;

template ArrayInlineExample() {
    signal input in0;
    signal input in1;
    signal input in2;

    // Establish bounds matching the thesis example:
    // x0 in [0, 5], x1 in [2, 7], x2 in [1, 4]
    signal x0;
    signal x1;
    signal x2;
    x0 <-- in0 % 5;
    x1 <-- (in1 == 0) ? 2 : 7;
    x2 <-- (in2 == 0) ? 1 : 4;

    signal output out_arr[3];

    // Inline array: takes min of all mins and max of all maxes
    // Expected bounds: [min(0, 2, 1), max(5, 7, 4)] = [0, 7]
    out_arr <== [x0, x1, x2];
}

component main = ArrayInlineExample();
