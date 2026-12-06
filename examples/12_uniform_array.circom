pragma circom 2.0.0;

template UniformArrayExample() {
    // In Circom's AST, declaring a variable array without an explicit initializer
    // creates a UniformArray initialized to 0: UniformArray(0, 3)
    var uniform_arr[3];

    signal output out;

    // Expected bounds for uniform_arr and out: Bounds(0) = [0, 0]
    out <== uniform_arr[0];
}

component main = UniformArrayExample();
