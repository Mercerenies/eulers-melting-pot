class Problem211 {
  static const Int LIMIT := 64_000_000;

  static Void main() {
    smallestDivisor := Int[,];
    sigma2 := Int[,];

    for (i := 0; i < LIMIT; i++) {
      smallestDivisor.push(-1);
      sigma2.push(-1);
    }

    for (i := 2; i < LIMIT; i++) {
      if (smallestDivisor[i] == -1) {
        // We've found a prime
        j := i;
        k := 1 + i * i;
        while (j < LIMIT) {
          sigma2[j] = k;
          j *= i;
          k += j * j;
        }
      }
      // Mark coprime divisors
      j := i * 2;
      while (j < LIMIT) {
        if (smallestDivisor[j] == -1) {
          smallestDivisor[j] = i;
        }
        j += i;
      }
    }

    // Now calculate sigma2 for numbers that are not prime powers.
    total := 1;  // We skip over the trivial case of i = 1.
    for (i := 2; i < LIMIT; i++) {
      if (sigma2[i] == -1) {
        d := smallestDivisor[i];
        a := d;
        while (i % (a * d) == 0) {
          a *= d;
        }
        b := i / a;
        sigma2[i] = sigma2[a] * sigma2[b];
      }
      s := sigma2[i];
      q := s.toFloat().sqrt().round().toInt();
      if (q * q == s) {
        total += i;
      }
    }

    echo(total);
  }
}
