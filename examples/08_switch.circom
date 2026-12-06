pragma circom 2.0.0;

template SwitchExample() {
    signal input cond;
    signal input in0;
    signal input in1;

    // Establish tight bounds for both branches:
    // e1 in [0, 5], e2 in [10, 20]
    signal e1;
    signal e2;
    e1 <-- in0 % 5;
    e2 <-- (in1 == 0) ? 10 : 20;

    signal output out_switch;

    // Switch (ternary) operation
    // Expected bounds: [min(0, 10), max(5, 20)] = [0, 20]
    out_switch <-- (cond == 0) ? e1 : e2;
}

component main = SwitchExample();
