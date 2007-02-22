
Control.Print.printDepth:=10000;

real_qelim
 (parse"exists x. a * x^2 + b * x + c = 0");

time real_qelim (parse"exists x. a * x^2 + b * x + c = 0");

time real_qelim (parse"exists x. a * x^3 + b * x^2 + c * x + d = 0");

time real_qelim (parse"exists x. a * x^2 + b * x + c = 0");

time real_qelim
 (parse"forall x. -(1) <= x /\\ x <= 1 ==> C * (x - 1) * (4 * x * a * C - x * C - 4 * a * C + C - 2) >= 0");

time real_qelim (parse"exists x y. 0 < x /\\ y < 0 /\\ x * r - x * t + t = q * x - s * x + s /\\ x * b - x * d + d = a * y - c * y + c");

time real_qelim
 (parse"exists r. 0 < r /\\ r < 1 /\\ 0 < (1 - 3 * r) * (a^2 + b^2) + 2 * a * r /\\ (2 - 3 * r) * (a^2 + b^2) + 4 * a * r - 2 * a - r < 0");

time real_qelim
 (parse"forall x y. (1 - t) * x <= (1 + t) * y /\\ (1 - t) * y <= (1 + t) * x ==> 0 <= y");

time real_qelim (parse"exists x2. x1^2 + x2^2 <= u1 /\\ x1^2 > u2");

time real_qelim (parse"exists x1 x2. x1^2 + x2^2 <= u1 /\\ x1^2 > u2");

time real_qelim (parse"exists r. 0 < r /\\ r < 1 /\\ (1 - 3 * r) * (a^2 + b^2) + 2 * a * r > 0 /\\ (2 - 3 * r) * (a^2 + b^2) + 4 * a * r - 2 * a - r < 0");

time real_qelim (parse"forall x y. (x + y)^2 <= c * (x^2 + y^2)");

time real_qelim (parse"forall a b. a * b * c <= a^2 + b^2");

time real_qelim
 (parse"exists w x y z. (a * w + b * y = 1) /\\ (a * x + b * z = 0) /\\ (c * w + d * y = 0) /\\ (c * x + d * z = 1)");

