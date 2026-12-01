//
// hello3dplot.cpp
//
// Example data for Seer's Array 3D Visualizer.
//
// Each section fills X, Y, and Z arrays and then calls a 'stop_*()' function.
// Put a breakpoint on those functions (or use the breakpoints in README),
// then open an Array 3D Visualizer on the arrays named in the comments.
//
// Sections:
//
//   1. Peaks       Grid layout, Z[y][x].   Hills and pits. Best for contours.
//   2. Saddle      Grid layout, Z[x][y].   Shows the 'Z order' selector.
//   3. Ripple      Grid layout, animated.  Use 'Auto' refresh and step 'stop_ripple'.
//   4. Scattered   Scattered layout.       Random X,Y points; a surface by triangulation.
//   5. Helix       One interleaved array.  xyz[] with stride 3 and offsets 0,1,2.
//

#include <stdio.h>
#include <stdlib.h>
#include <math.h>

//
// Grid sizes. nx and ny differ on purpose so a wrong 'Z order' looks wrong.
//
#define PEAKS_NX     49
#define PEAKS_NY     41

#define SADDLE_NX    31
#define SADDLE_NY    21

#define RIPPLE_N     61
#define RIPPLE_STEPS 40

#define SCATTER_N    1500

#define HELIX_N      400

//
// 1. Peaks. A sum of Gaussians (the classic 'peaks' function).
//    z[j][i] = peaks(x[i], y[j])      Z order: Z[y][x]
//
double peaks_x[PEAKS_NX];
double peaks_y[PEAKS_NY];
double peaks_z[PEAKS_NY][PEAKS_NX];

//
// 2. Saddle. A hyperbolic paraboloid with a tilt.
//    z[i][j] = saddle(x[i], y[j])     Z order: Z[x][y]
//
float  saddle_x[SADDLE_NX];
float  saddle_y[SADDLE_NY];
float  saddle_z[SADDLE_NX][SADDLE_NY];

//
// 3. Ripple. A damped circular wave that moves with time.
//    z[j][i] = ripple(x[i], y[j], t)  Z order: Z[y][x]
//
double ripple_x[RIPPLE_N];
double ripple_y[RIPPLE_N];
double ripple_z[RIPPLE_N][RIPPLE_N];

//
// 4. Scattered. Random X,Y points on a 'sombrero' (sinc) surface.
//    z[k] = sombrero(x[k], y[k])
//
double scatter_x[SCATTER_N];
double scatter_y[SCATTER_N];
double scatter_z[SCATTER_N];

//
// 5. Helix. One array of interleaved points: x0,y0,z0, x1,y1,z1, ...
//
double helix_xyz[HELIX_N * 3];

//
// Fill an array with evenly spaced values from 'lo' to 'hi'.
//
template <typename T>
static void linspace (T* a, int n, double lo, double hi) {

    for (int i=0; i<n; i++) {
        a[i] = (T)(lo + (hi - lo) * i / (n - 1));
    }
}

static double peaks (double x, double y) {

    return 3.0 * (1.0-x)*(1.0-x) * exp(-x*x - (y+1.0)*(y+1.0))
         - 10.0 * (x/5.0 - x*x*x - pow(y,5)) * exp(-x*x - y*y)
         - 1.0/3.0 * exp(-(x+1.0)*(x+1.0) - y*y);
}

static double saddle (double x, double y) {

    return x*x - y*y + 0.5*x;
}

static double ripple (double x, double y, double t) {

    double r = sqrt(x*x + y*y);

    return cos(2.0*r - t) * exp(-0.25*r);
}

static double sombrero (double x, double y) {

    double r = sqrt(x*x + y*y);

    if (r < 1e-9) {
        return 1.0;
    }

    return sin(r) / r;
}

//
// Breakpoint targets. One per section.
//
void stop_peaks     () { printf("  peaks     : x[%d] y[%d] z[%d][%d]\n", PEAKS_NX,  PEAKS_NY,  PEAKS_NY,  PEAKS_NX);  }
void stop_saddle    () { printf("  saddle    : x[%d] y[%d] z[%d][%d]\n", SADDLE_NX, SADDLE_NY, SADDLE_NX, SADDLE_NY); }
void stop_ripple    (int step) { printf("  ripple    : step %d of %d\n", step+1, RIPPLE_STEPS); }
void stop_scattered () { printf("  scattered : %d points\n", SCATTER_N); }
void stop_helix     () { printf("  helix     : %d points, interleaved\n", HELIX_N); }

int main (void) {

    printf("Hello 3D plot!\n");

    //
    // 1. Peaks.
    //
    // Visualizer:
    //   X: peaks_x  length 49
    //   Y: peaks_y  length 41
    //   Z: peaks_z  length 2009 (49*41)   float64
    //   Layout Auto (or Grid), Z order Z[y][x].
    //   Try: Surface + Wireframe, Contours 'Surface + floor', 15 levels.
    //        Heat map with contours for a topographic map.
    //
    linspace(peaks_x, PEAKS_NX, -3.0, 3.0);
    linspace(peaks_y, PEAKS_NY, -3.0, 3.0);

    for (int j=0; j<PEAKS_NY; j++) {
        for (int i=0; i<PEAKS_NX; i++) {
            peaks_z[j][i] = peaks(peaks_x[i], peaks_y[j]);
        }
    }

    stop_peaks();

    //
    // 2. Saddle.
    //
    // Visualizer:
    //   X: saddle_x  length 31
    //   Y: saddle_y  length 21
    //   Z: saddle_z  length 651 (31*21)    float32
    //   Layout Grid, Z order Z[x][y].  (Z[y][x] gives a scrambled surface.)
    //   Try: Surface, Contours 'Floor', Projections on. The contours are hyperbolas.
    //
    linspace(saddle_x, SADDLE_NX, -2.0, 2.0);
    linspace(saddle_y, SADDLE_NY, -1.5, 1.5);

    for (int i=0; i<SADDLE_NX; i++) {
        for (int j=0; j<SADDLE_NY; j++) {
            saddle_z[i][j] = (float)saddle(saddle_x[i], saddle_y[j]);
        }
    }

    stop_saddle();

    //
    // 3. Ripple. Animated.
    //
    // Visualizer:
    //   X: ripple_x  length 61
    //   Y: ripple_y  length 61
    //   Z: ripple_z  length 3721 (61*61)   float64
    //   Check 'Auto' and continue to the next 'stop_ripple' breakpoint.
    //   Try: Surface, Contours 'Surface', 12 levels, Colors 'Cool-warm'.
    //
    linspace(ripple_x, RIPPLE_N, -8.0, 8.0);
    linspace(ripple_y, RIPPLE_N, -8.0, 8.0);

    for (int step=0; step<RIPPLE_STEPS; step++) {

        double t = step * (2.0 * M_PI / RIPPLE_STEPS);

        for (int j=0; j<RIPPLE_N; j++) {
            for (int i=0; i<RIPPLE_N; i++) {
                ripple_z[j][i] = ripple(ripple_x[i], ripple_y[j], t);
            }
        }

        stop_ripple(step);
    }

    //
    // 4. Scattered.
    //
    // Visualizer:
    //   X: scatter_x  length 1500
    //   Y: scatter_y  length 1500
    //   Z: scatter_z  length 1500          float64
    //   Layout Auto (or Scattered).
    //   Try: Scatter with Drop lines, then Surface with Contours 'Surface + floor'.
    //
    srand(577);

    for (int k=0; k<SCATTER_N; k++) {
        scatter_x[k] = -12.0 + 24.0 * rand() / (double)RAND_MAX;
        scatter_y[k] = -12.0 + 24.0 * rand() / (double)RAND_MAX;
        scatter_z[k] = sombrero(scatter_x[k], scatter_y[k]);
    }

    stop_scattered();

    //
    // 5. Helix. A conical spiral in one interleaved array.
    //
    // Visualizer (the same variable in all three rows):
    //   X: helix_xyz  length 1200  offset 0  stride 3
    //   Y: helix_xyz  length 1200  offset 1  stride 3
    //   Z: helix_xyz  length 1200  offset 2  stride 3   float64
    //   Layout Scattered.
    //   Try: Line with Projections, or Scatter with Drop lines.
    //
    for (int k=0; k<HELIX_N; k++) {

        double t = k * (8.0 * M_PI / (HELIX_N - 1));
        double r = 1.0 + 0.15 * t;

        helix_xyz[3*k + 0] = r * cos(t);
        helix_xyz[3*k + 1] = r * sin(t);
        helix_xyz[3*k + 2] = 0.2 * t;
    }

    stop_helix();

    printf("Goodbye 3D plot!\n");

    return 0;
}
