
import java.util.TreeSet;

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
      if ((x1 >= x0) || (y1 >= y0) || (z1 >= z0)) {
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
  }

  public static long trueMod(long a, long b) {
    return (a % b + b) % b;
  }

  public static long[] laggedFibonacciGenerator() {
    long[] s = new long[300_000];
    for (int i = 0; i < 55; i++) {
      int k = i + 1;
      s[i] = trueMod(100_003 - 200_003 * k + 300_007 * k * k * k, 1_000_000);
    }
    for (int i = 56; i < 300_000; i++) {
      s[i] = trueMod(s[i - 24] + s[i - 55], 1_000_000);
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
    TreeSet<Long> allXPoints = new TreeSet<>();
    TreeSet<Long> allYPoints = new TreeSet<>();
    TreeSet<Long> allZPoints = new TreeSet<>();

    for (Cuboid cuboid : cuboids) {
      allXPoints.add(cuboid.x0);
      allXPoints.add(cuboid.x0 + cuboid.dx);
      allYPoints.add(cuboid.y0);
      allYPoints.add(cuboid.y0 + cuboid.dy);
      allZPoints.add(cuboid.z0);
      allZPoints.add(cuboid.z0 + cuboid.dz);
    }

    System.out.println(allXPoints.size());
    System.out.println(allYPoints.size());
    System.out.println(allZPoints.size());
  }

  public static void main(String[] args) {
    runUnionAlgorithm();
  }
}
