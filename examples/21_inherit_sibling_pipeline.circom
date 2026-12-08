pragma circom 2.0.0;

// Test 7: Sibling pipeline (Producer.out feeds directly into Consumer.in)
template Producer() {
    signal input in;
    signal output out;

    // Always [0, 1]
    out <-- (in == 0);
}

template Consumer() {
    signal input in;
    signal output out;

    // Expected: in in [0, 1], out in [5, 6]
    out <== in + 5;
}

template Main() {
    signal input a;
    signal output res;

    component prod = Producer();
    component cons = Consumer();

    prod.in <== a;
    cons.in <== prod.out; // Consumer's input depends on Producer's output!
    res <== cons.out;     // Expected: [5, 6]
}

component main = Main();
