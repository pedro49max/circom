pragma circom 2.0.0;

template PrefixExample() {
    signal input in0;

    // Establish tight input bound: x0 in [1, 2]
    signal x0;
    x0 <-- (in0 == 0) ? 1 : 2;

    signal output out_sub;
    signal output out_not;
    signal output out_comp;

    // Prefix operations
    out_sub  <== -x0;  // Expected bounds: [-2 + prime - 1, -1 + prime - 1]
    out_not  <-- !x0;  // Expected bounds: [0, 1]
    out_comp <-- ~x0;  // Expected bounds: [0, 2 * 2] = [0, 4]
}

component main = PrefixExample();
