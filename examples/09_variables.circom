pragma circom 2.0.0;

template VariablesExample() {
    // 'unknown_in' has no prior bounds in the context -> defaults to [0, prime)
    signal input unknown_in;

    // 'bounded_sig' is added to the context with bounds [0, 10]
    signal bounded_sig;
    bounded_sig <-- unknown_in % 10;

    signal output out_known;
    signal output out_unknown;

    // Variable lookup in context:
    out_known   <== bounded_sig; // Found in context -> clones [0, 10]
    out_unknown <== unknown_in;  // Not in context   -> [0, prime)
}

component main = VariablesExample();
