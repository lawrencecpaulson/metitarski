val a = Array.tabulate (20, fn k => k*k);
val v = Vector.tabulate (5, fn k => ~2*k);

(*new*)
Array.copyVec {di=1, dst=a, src = VectorSlice.vector(VectorSlice.slice(v, 2, SOME 3))};

(*old*)
Array.copyVec{di=1, dst=a, len = SOME 3, si=2, src=v};

