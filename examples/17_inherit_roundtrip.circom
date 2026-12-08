pragma circom 2.0.0;

// Test 3: Full roundtrip (Father -> Child -> Father)
template Child() {
    signal input in;
    signal output out;

    // Expected after Step 2: in is [0, 5], out is [0, 10]
    out <== in * 2;
}

template Main() {
    signal input a;
    signal output final_out;

    component c = Child();
    c.in <-- a % 5; // [0, 5]

    // Expected after Step 3: c.out is [0, 10], final_out is [1, 11]
    final_out <== c.out + 1;
}

component main = Main();
