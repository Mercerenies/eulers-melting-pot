
// Attempt at inclusion-exclusion. I think this should work and
// there's probably just a subtle bug in my implementation.
//
// Runs in 40sec but is incorrect.

import java.util.ArrayList;
import java.util.Arrays;

public class problem212 {
  public static record Point3D(long x, long y, long z) {}

  public static record Cuboid(
    long x0,
    long y0,
    long z0,
    long dx,
    long dy,
    long dz
  ) {
    public static final Cuboid EMPTY = new Cuboid(0L, 0L, 0L, 0L, 0L, 0L);

    public static Cuboid fromEndpoints(long x0, long y0, long z0, long x1, long y1, long z1) {
      if ((x1 <= x0) || (y1 <= y0) || (z1 <= z0)) {
        return EMPTY;
      }
      return new Cuboid(x0, y0, z0, x1 - x0, y1 - y0, z1 - z0);
    }

    public long getArea() {
      return dx * dy * dz;
    }

    public boolean isEmpty() {
      return this.getArea() == 0;
    }

    public Cuboid intersection(Cuboid that) {
      long x0 = Math.max(this.x0, that.x0);
      long y0 = Math.max(this.y0, that.y0);
      long z0 = Math.max(this.z0, that.z0);
      long x1 = Math.min(this.x0 + this.dx, that.x0 + that.dx);
      long y1 = Math.min(this.y0 + this.dy, that.y0 + that.dy);
      long z1 = Math.min(this.z0 + this.dz, that.z0 + that.dz);
      return Cuboid.fromEndpoints(x0, y0, z0, x1, y1, z1);
    }
  }

  // Inclusion-exclusion style union. Union the cubes and remember the
  // area we need to exclude from our "double count".
  public static class UnionOfCuboids {
    private ArrayList<Cuboid> cuboids;
    private UnionOfCuboids negativeArea;

    public UnionOfCuboids() {
      cuboids = new ArrayList<>();
      negativeArea = null;
    }

    private void appendNegative(Cuboid cuboid) {
      if (cuboid.isEmpty()) {
        return;
      }
      if (negativeArea == null) {
        negativeArea = new UnionOfCuboids();
      }
      negativeArea.append(cuboid);
    }

    public void append(Cuboid newCuboid) {
      if (newCuboid.isEmpty()) {
        return;
      }

      // First, figure out if this is the SAME cuboid
      for (Cuboid existingCuboid : cuboids) {
        if (existingCuboid.equals(newCuboid)) {
          // Nothing to do.
          return;
        }
      }

      for (Cuboid existingCuboid : cuboids) {
        Cuboid intersection = existingCuboid.intersection(newCuboid);
        appendNegative(intersection);
      }
      cuboids.add(newCuboid);
    }

    public long getArea() {
      long area = 0L;
      for (Cuboid cuboid : cuboids) {
        area += cuboid.getArea();
      }
      if (negativeArea != null) {
        area -= negativeArea.getArea();
      }
      return area;
    }

    public void debugPrintMetadata() {
      System.out.println("** " + cuboids.size());
      if (negativeArea != null) {
        negativeArea.debugPrintMetadata();
      }
    }
  }

  public static long trueMod(long a, long b) {
    return (a % b + b) % b;
  }

  public static long[] laggedFibonacciGenerator() {
    long[] s = new long[300_000];
    for (int i = 0; i < 55; i++) {
      long k = i + 1;
      s[i] = trueMod(100_003L - 200_003L * k + 300_007L * k * k * k, 1_000_000L);
    }
    for (int i = 55; i < 300_000; i++) {
      s[i] = trueMod(s[i - 24] + s[i - 55], 1_000_000L);
    }
    return s;
  }

  public static Cuboid[] getAllCuboids() {
    long[] s = laggedFibonacciGenerator();

    Cuboid[] cuboids = new Cuboid[50_000];
    for (int n = 1; n <= 50_000; n++) {
      cuboids[n - 1] = new Cuboid(
        trueMod(s[6 * n - 6], 10_000),
        trueMod(s[6 * n - 5], 10_000),
        trueMod(s[6 * n - 4], 10_000),
        1 + trueMod(s[6 * n - 3], 399),
        1 + trueMod(s[6 * n - 2], 399),
        1 + trueMod(s[6 * n - 1], 399)
      );
    }
    return cuboids;
  }

  public static void runUnionAlgorithm() {
    Cuboid[] cuboids = getAllCuboids();
    UnionOfCuboids union = new UnionOfCuboids();
    int i = 0;
    for (Cuboid cuboid : cuboids) {
      union.append(cuboid);
      i += 1;
    }

    union.debugPrintMetadata();

    System.out.println(union.getArea());
  }

  public static void main(String[] args) {
    runUnionAlgorithm();
  }
}
