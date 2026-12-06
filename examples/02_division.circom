pragma circom 2.0.0;

template DivisionExample() {
    signal input in0;
    signal input in1;

    // Establish tight input bounds:
    // x0 in [10, 20], x1 in [2, 5] (min >= 1 to avoid division by zero)
    signal x0;
    signal x1;
    x0 <-- (in0 == 0) ? 10 : 20;
    x1 <-- (in1 == 0) ? 2 : 5;

    signal output out_div;
    signal output out_int_div;

    // Division infix operations
    out_div <-- x0 / x1;      // Field division: Expected bounds [0, prime)
    out_int_div <-- x0 \ x1; // Integer division: Expected bounds [0, 20/2] = [0, 10]
}

component main = DivisionExample();
