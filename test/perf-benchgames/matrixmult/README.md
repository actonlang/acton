## Matrix multiplication benchmark

This benchmark is from [plb2 (Programming language benchmark 2)](https://github.com/attractivechaos/plb2).

On Apple M4 hardware, if you compile it with `acton 1.act --fast --loop-backend=zig`, you can expect to run it with command line argument 1500, i.e. to generate and multiply two 1500x1500 float64 matrices, in ca 25 milliseconds, relying on the M4's SME (Scalable Matrix Extension). On hardware without SME, or compiling without `--loop-backend=zig`, expect an order of magnitude slower execution.
