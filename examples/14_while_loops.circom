pragma circom 2.0.0;

template WhileLoopsExample() {
    // Signal input makes the number of loop iterations unknown at compile time.
    signal input limit;

    var counter = 0;
    var flag = 0;
    var fixed_val = 0;
    var safe_sum = 0;

    while (counter < limit) {
        // Loop-unsafe: depends on the number of iterations
        counter = counter + 1;

        // Loop-safe: boolean operation always stays in [0, 1]
        flag = (counter == 5);

        // Loop-safe: constant assignment always stays in [7, 7]
        fixed_val = 7;

        // Loop-safe: infix operation whose operands are both loop-safe
        safe_sum = fixed_val + flag;
    }

    signal output out_unsafe;
    signal output out_safe_bool;
    signal output out_safe_const;
    signal output out_safe_expr;

    out_unsafe     <-- counter;   // Expected bounds: [0, prime) (loop-unsafe)
    out_safe_bool  <-- flag;      // Expected bounds: [0, 1]     (loop-safe)
    out_safe_const <-- fixed_val; // Expected bounds: [7, 7]     (loop-safe)
    out_safe_expr  <-- safe_sum;  // Expected bounds: [7, 8]     (loop-safe)
}

component main = WhileLoopsExample();
