pragma circom 2.0.0;

template NumbersExample() {
    signal output out_five;
    signal output out_fortytwo;

    // Literal numbers: min and max equal the number itself
    out_five     <== 5;  // Expected bounds: [5, 5]
    out_fortytwo <== 42; // Expected bounds: [42, 42]
}

component main = NumbersExample();
