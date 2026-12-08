pragma circom 2.0.0;

template ConditionalsExample() {
    // Signal input makes the branch condition unknown at compile time,
    // forcing the compiler to analyze both branches and merge their contexts.
    signal input cond;
    signal input in0;

    var x = 0;
    var y = 0;
    var z = 2; // Initial bounds: [2, 2]

    if (cond == 0) {
        // If-branch context:
        x = 5;        // x -> [5, 5]
        y = in0 % 3;  // y -> [0, 3]
        z = 8;        // z -> [8, 8] (modified only in the if-branch)
    } else {
        // Else-branch context:
        x = 10;       // x -> [10, 10]
        y = 6;        // y -> [6, 6]
    }

    signal output out_x;
    signal output out_y;
    signal output out_z;

    // Merged bounds: [min(min_if, min_else), max(max_if, max_else)]
    out_x <-- x; // Expected bounds: [min(5, 10), max(5, 10)] = [5, 10]
    out_y <-- y; // Expected bounds: [min(0, 6),  max(3, 6)]  = [0, 6]
    out_z <-- z; // Expected bounds: [min(8, 2),  max(8, 2)]  = [2, 8]
}

component main = ConditionalsExample();
