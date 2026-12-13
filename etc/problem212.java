
import java.util.HashSet;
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

    // Returns null if no subdivision needed to be done.
    public ArrayList<Cuboid> subdivideAt(long xp, long yp, long zp) {
      ArrayList<Cuboid> cuboids = new ArrayList<>();
      cuboids.add(Cuboid.fromEndpoints(x0, y0, z0, xp, y0 + dy, z0 + dz));
      cuboids.add(Cuboid.fromEndpoints(x0, y0, z0, x0 + dx, yp, z0 + dz));
      cuboids.add(Cuboid.fromEndpoints(x0, y0, z0, x0 + dx, y0 + dy, zp));
      cuboids.add(Cuboid.fromEndpoints(xp, y0, z0, x0 + dx, y0 + dy, z0 + dz));
      cuboids.add(Cuboid.fromEndpoints(x0, yp, z0, x0 + dx, y0 + dy, z0 + dz));
      cuboids.add(Cuboid.fromEndpoints(x0, y0, zp, x0 + dx, y0 + dy, z0 + dz));
      cuboids.removeIf(cuboid -> cuboid.isEmpty());
      if (cuboids.size() == 1) {
        return null;
      }
      return cuboids;
    }

    public boolean isInsideOf(Cuboid that) {
      return (this.x0 >= that.x0) && (this.y0 >= that.y0) && (this.z0 >= that.z0) && (this.x0 + this.dx <= that.x0 + that.dx) && (this.y0 + this.dy <= that.y0 + that.dy) && (this.z0 + this.dz <= that.z0 + that.dz);
    }
  }

  public static class UnionOfCuboids {
    private HashSet<Cuboid> cuboids;

    // Invariant: The cuboids provided here MUST be disjoint.
    public UnionOfCuboids(HashSet<Cuboid> cuboids) {
      this.cuboids = cuboids;
    }

    public UnionOfCuboids(Cuboid... cuboids) {
      this(new HashSet<>(Arrays.asList(cuboids)));
    }

    public long getArea() {
      long area = 0;
      for (Cuboid cuboid : cuboids) {
        area += cuboid.getArea();
      }
      return area;
    }
  }

  public static void main(String[] args) {
    
  }
}
