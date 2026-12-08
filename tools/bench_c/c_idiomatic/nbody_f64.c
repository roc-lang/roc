#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

int main(int argc, char **argv) {
    (void)argv;
    const double pi = 3.141592653589793;
    const double solar_mass = 4.0 * pi * pi;
    const double days_per_year = 365.24;

    double *x = (double *)malloc(5 * sizeof(double));
    double *y = (double *)malloc(5 * sizeof(double));
    double *z = (double *)malloc(5 * sizeof(double));
    double *vx = (double *)malloc(5 * sizeof(double));
    double *vy = (double *)malloc(5 * sizeof(double));
    double *vz = (double *)malloc(5 * sizeof(double));
    double *mass = (double *)malloc(5 * sizeof(double));
    if (!x || !y || !z || !vx || !vy || !vz || !mass) return 1;

    double x0[5] = {0.0, 4.84143144246472090, 8.34336671824457987, 12.8943695621391310, 15.3796971148509165};
    double y0[5] = {0.0, -1.16032004402742839, 4.12479856412430479, -15.1111514016986312, -25.9193146099879641};
    double z0[5] = {0.0, -0.103622044471123109, -0.403523417114321381, -0.223307578892655734, 0.179258772950371181};
    double vx0[5] = {0.0, 1.66007664274403694e-3 * days_per_year, -2.76742510726862411e-3 * days_per_year, 2.96460137564761618e-3 * days_per_year, 2.68067772490389322e-3 * days_per_year};
    double vy0[5] = {0.0, 7.69901118419740425e-3 * days_per_year, 4.99852801234917238e-3 * days_per_year, 2.37847173959480950e-3 * days_per_year, 1.62824170038242295e-3 * days_per_year};
    double vz0[5] = {0.0, -6.90460016972063023e-5 * days_per_year, 2.30417297573763929e-5 * days_per_year, -2.96589568540237556e-5 * days_per_year, -9.51592254519715870e-5 * days_per_year};
    double m0[5] = {solar_mass, 9.54791938424326609e-4 * solar_mass, 2.85885980666130812e-4 * solar_mass, 4.36624404335156298e-5 * solar_mass, 5.15138902046611451e-5 * solar_mass};

    for (int i = 0; i < 5; i++) {
        x[i] = x0[i]; y[i] = y0[i]; z[i] = z0[i];
        vx[i] = vx0[i]; vy[i] = vy0[i]; vz[i] = vz0[i];
        mass[i] = m0[i];
    }

    double px = 0.0, py = 0.0, pz = 0.0;
    for (int k = 0; k < 5; k++) {
        px += vx[k] * mass[k];
        py += vy[k] * mass[k];
        pz += vz[k] * mass[k];
    }
    vx[0] = -px / solar_mass;
    vy[0] = -py / solar_mass;
    vz[0] = -pz / solar_mass;

    const double dt = 0.01;
    uint64_t steps = 1000000ULL + (uint64_t)(argc - 1);
    for (uint64_t step = 0; step < steps; step++) {
        for (int i = 0; i < 5; i++) {
            double xi = x[i], yi = y[i], zi = z[i], mi = mass[i];
            double vxi = vx[i], vyi = vy[i], vzi = vz[i];
            for (int j = i + 1; j < 5; j++) {
                double dx = xi - x[j];
                double dy = yi - y[j];
                double dz = zi - z[j];
                double d2 = dx * dx + dy * dy + dz * dz;
                double dist = sqrt(d2);
                double mag = dt / (d2 * dist);
                double mj = mass[j];
                vxi -= dx * mj * mag;
                vyi -= dy * mj * mag;
                vzi -= dz * mj * mag;
                vx[j] += dx * mi * mag;
                vy[j] += dy * mi * mag;
                vz[j] += dz * mi * mag;
            }
            vx[i] = vxi; vy[i] = vyi; vz[i] = vzi;
        }
        for (int u = 0; u < 5; u++) {
            x[u] += dt * vx[u];
            y[u] += dt * vy[u];
            z[u] += dt * vz[u];
        }
    }

    double e = 0.0;
    for (int a = 0; a < 5; a++) {
        double vxa = vx[a], vya = vy[a], vza = vz[a], ma = mass[a];
        e += 0.5 * ma * (vxa * vxa + vya * vya + vza * vza);
        for (int b = a + 1; b < 5; b++) {
            double dx = x[a] - x[b];
            double dy = y[a] - y[b];
            double dz = z[a] - z[b];
            e -= (ma * mass[b]) / sqrt(dx * dx + dy * dy + dz * dz);
        }
    }
    double scaled = e * 1000000.0;
    printf("nbody=%.15g\n", scaled);
    free(x); free(y); free(z); free(vx); free(vy); free(vz); free(mass);
    return 0;
}
