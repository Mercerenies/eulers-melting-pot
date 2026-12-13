
// Inclusion-exclusion in 21 seconds in Java :D

import java.util.ArrayList;
import java.util.Arrays;

public class problem212_1 {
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
  // area we need to exclude from our "double count", and then the
  // area we need to re-include from our exclusion, and so on ad
  // infinitum.
  public static class UnionOfCuboids {
    private ArrayList<ArrayList<Cuboid>> cuboidsByStage;

    public UnionOfCuboids() {
      cuboidsByStage = new ArrayList<>();
      cuboidsByStage.add(new ArrayList<>());
    }

    public void append(Cuboid newCuboid) {
      if (newCuboid.isEmpty()) {
        return;
      }

      for (int i = cuboidsByStage.size() - 1; i >= 0; i--) {
        for (Cuboid existingCuboid : cuboidsByStage.get(i)) {
          Cuboid intersection = existingCuboid.intersection(newCuboid);
          if (!intersection.isEmpty()) {
            if (i == cuboidsByStage.size() - 1) {
              // Need to append a new stage.
              cuboidsByStage.add(new ArrayList<>());
            }
            cuboidsByStage.get(i + 1).add(intersection);
          }
        }
      }
      // Finally, add the cuboid to the first stage (which always
      // exists).
      cuboidsByStage.get(0).add(newCuboid);
    }

    public long getArea() {
      long sign = 1L;
      long area = 0L;
      for (ArrayList<Cuboid> stage : cuboidsByStage) {
        for (Cuboid cuboid : stage) {
          area += sign * cuboid.getArea();
        }
        sign *= -1;
      }
      return area;
    }

    public void debugPrintMetadata() {
      for (ArrayList<Cuboid> cuboids : cuboidsByStage) {
        System.out.println("** " + cuboids.size());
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
    for (Cuboid cuboid : cuboids) {
      union.append(cuboid);
    }

    union.debugPrintMetadata();

    System.out.println(union.getArea());
  }

  public static void main(String[] args) {
    runUnionAlgorithm();
  }
}
