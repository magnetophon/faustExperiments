declare name "virtualMicGaunt";
declare version "0.1";
declare author "Bart Brouns";
declare license "AGPL-3.0-only";
declare copyright "2026, Bart Brouns";
import("stdfaust.lib");

// ambisonic order, must be the same as in virtualMic.dsp
order = 7;

process = gauntStream(order);


// Generates the Gaunt coefficients that virtualMic.dsp needs for ambisonicOut = 1:
//   G(i,j,c) = mean over the sphere of Y_i * Y_j * Y_c
// with Y the SN3D real spherical harmonics, ACN index i = n*(n+1) + m.
//
// Output: one channel, one coefficient per sample, for all (N+1)^6 triples:
//   sample t = (i*nch + j)*nch + c
// Render exactly (N+1)^6 samples of this, and turn the result into a .lib
// with virtualMicGaunt.sh.
//
// The integral is done by quadrature: Gauss-Legendre in sin(elevation),
// equally spaced azimuths. That is exact up to degree 3N, and the integrand
// has degree 3N. The harmonics and the weights are computed once into tables
// when the DSP starts, after that every sample is a sum over the points.

gauntStream(N) = (ba.time : gaunt)
with {
  nch = (N+1)*(N+1);
  nrRings = int((3*N+2)/2);
  nrAzimuthSamples = 3*N+1;
  nrPoints = nrRings*nrAzimuthSamples;

  // t -> G(i,j,c)
  gaunt(t) =
    sum(q, nrPoints, weight(q) * harmonic(i, q) * harmonic(j, q) * harmonic(c, q))
  with {
    i = min(nch-1, int(t/(nch*nch)));
    j = int(t/nch) % nch;
    c = int(t) % nch;
  };

  // ---- tables, filled at start-up -----------------------------------------
  // the harmonics: index k*nrPoints + q
  harmonic(k, q) = rdtable(nch*nrPoints, harmonicInit, max(0, min(nch-1, int(k)))*nrPoints + q);
  harmonicInit = ba.selectn(nch, k, par(i, nch, sh(i, z, sqrt(1 - z*z), az)))
  with {
    idx = int(ba.time);
    k = min(nch-1, int(idx/nrPoints));
    q = idx % nrPoints;
    z = ringZ(int(q/nrAzimuthSamples));
    az = 2*ma.PI*(q % nrAzimuthSamples)/nrAzimuthSamples;
  };

  // the integration weights, normalised to add up to 1
  weight(q) = rdtable(nrPoints, weightInit, q);
  weightInit = area(ringZ(min(nrRings-1, int(int(ba.time)/nrAzimuthSamples))))
  with {
    area(z) = 1 / (nrAzimuthSamples * (1 - z*z) * slope * slope)
    with {
      slope = nrRings * (legendre(nrRings-1, z) - z*legendre(nrRings, z))
              / (1 - z*z);
    };
  };

  // the roots of P_nrRings, by Newton's method
  ringZ(r) = cos(ma.PI * (r+0.75) / (nrRings+0.5)) : seq(k, 5, newton(nrRings));

  // ---- spherical harmonics (the same as in virtualMic.dsp) ----------------
  // SN3D, ACN index i = n*(n+1) + m
  // s and c are the sine and cosine of the elevation
  sh(i, s, c, az) = norm * alp(n-am, am, s, c) * trig
  with {
    n = degree(i);
    m = index(i);
    am = abs(m);
    norm = sqrt((2 - (m == 0)) * fact(n-am) / fact(n+am));
    trig = select2(m < 0, cos(am*az), sin(am*az));
  };

  degree(i) = int(sqrt(i));
  index(i) = i - degree(i)*(degree(i)+1);

  // associated Legendre function P_(k+m)^m (s), with c = sqrt(1-s^2),
  // without the Condon-Shortley phase
  alp(0, m, s, c) = dfact(m) * pow(c, m);
  alp(1, m, s, c) = (2*m+1) * s * alp(0, m, s, c);
  alp(k, m, s, c) =
    ((2*(k+m)-1) * s * alp(k-1, m, s, c) - (k+2*m-1) * alp(k-2, m, s, c)) / k;

  // (2m-1)!!
  dfact(0) = 1.0;
  dfact(m) = (2*m-1) * dfact(m-1);

  fact(0) = 1.0;
  fact(n) = n * fact(n-1);

  legendre(0, x) = 1.0;
  legendre(1, x) = x;
  legendre(n, x) = ((2*n-1) * x * legendre(n-1, x) - (n-1) * legendre(n-2, x)) / n;

  // one Newton step towards a root of P_L
  newton(L, x) = x - p * (x*x - 1) / (L * (x*p - legendre(L-1, x)))
  with {
    p = legendre(L, x);
  };
};
