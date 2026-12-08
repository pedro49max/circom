pragma circom 2.0.0;

// Test 5: Same Child template called by two different Father templates
// Child must take the union (least precise bounds) of both fathers.
template Child() {
    signal input in;
    signal output out;

    // FatherA sends [2, 4], FatherB sends [6, 10]
    // Expected merged bounds: in in [2, 10], out in [3, 11]
    out <== in + 1;
}

template FatherA() {
    signal input a;
    signal output out;

    component c = Child();
    c.in <-- (a == 0) ? 2 : 4; // [2, 4]
    out <== c.out;             // Expected: [3, 11]
}

template FatherB() {
    signal input b;
    signal output out;

    component c = Child();
    c.in <-- (b == 0) ? 6 : 10; // [6, 10]
    out <== c.out;              // Expected: [3, 11]
}

template Main() {
    signal input x;
    signal input y;
    signal output out_a;
    signal output out_b;

    component fa = FatherA();
    component fb = FatherB();
    fa.a <== x;
    fb.b <== y;

    out_a <== fa.out;
    out_b <== fb.out;
}

component main = Main();
