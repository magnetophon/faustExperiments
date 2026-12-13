declare name "virtualMic";
declare version "0.2";
declare author "Bart Brouns";
declare license "AGPL-3.0-only";
declare copyright "2026, Bart Brouns";
import("stdfaust.lib");

// ambisonic order, 1 or higher
order = 4;

process = virtualMic(order);


// Virtual microphone of order N.
// Input: AmbiX (ACN channel order, SN3D normalisation), (N+1)^2 channels.

// smooth the gains, not the angles, so the +/-180 degree wrap doesn't sweep
virtualMic(N) =
  si.bus(nch), par(i, nch, gain(i) : si.smoo)
  : ro.interleave(nch, 2) : par(i, nch, *) :> _
with {
  nch = (N+1)*(N+1);
  deg2rad = ma.PI/180;

  az = hslider("[0]azimuth [unit:deg] [style:knob]", 0, -180, 180, 0.1) * deg2rad;
  el = hslider("[1]elevation [unit:deg] [style:knob]", 0, -90, 90, 0.1) * deg2rad;
  // 0        = omni
  // k/(2N)   = cardioid of order k, for k = 1..N
  // 0.75     = max-rE of order N (small rear lobes)
  // 1        = hypercardioid of order N (maximum directivity)
  // 2        = figure-8 (first order)
  pattern = hslider("[2]pattern [style:knob]", 0.5, 0, 2, 0.01);

  // ---- pattern: one weight per ambisonic degree n -------------------------
  // The on-axis response is sum(a_n * P_n(cos(angle))), and the weights of
  // every pattern add up to 1, so the on-axis gain is always 1.

  // position in the list of patterns:
  // 0..N = omni and cardioids, N+1 = max-rE, N+2 = hypercardioid, N+3 = figure-8
  pos = 2*N*min(pattern, 0.5)
      + 4*max(0, min(pattern, 1) - 0.5)
      + max(0, pattern - 1);
  hat(j) = max(0, 1 - abs(pos - j));

  weight(n) =
      sum(k, N+1, cardioid(k, n) * hat(k))
    + maxre(n) * hat(N+1)
    + hyper(n) * hat(N+2)
    + (n == 1) * hat(N+3);

  fact(0) = 1.0;
  fact(n) = n * fact(n-1);

  // Legendre expansion of ((1+cos(angle))/2)^k
  cardioid(k, n) =
    (n <= k) * (2*n+1) * fact(k) * fact(k) / (fact(max(0, k-n)) * fact(k+n+1));

  maxre(n) = (2*n+1) * legendre(n, rE) / sum(k, N+1, (2*k+1) * legendre(k, rE));

  hyper(n) = (2*n+1) / ((N+1)*(N+1));

  legendre(0, x) = 1.0;
  legendre(1, x) = x;
  legendre(n, x) = ((2*n-1) * x * legendre(n-1, x) - (n-1) * legendre(n-2, x)) / n;

  // rE = largest root of P_(N+1), found with Newton's method at compile time
  rE = cos(0.75*ma.PI / (N+1.5)) : seq(i, 4, newton);
  newton(x) = x - p * (x*x - 1) / ((N+1) * (x*p - legendre(N, x)))
  with {
    p = legendre(N+1, x);
  };

  // ---- look direction: SN3D spherical harmonics ---------------------------
  // ACN index i = n*(n+1) + m
  gain(i) = weight(n) * norm * alp(n-am, am) * trig
  with {
    n = int(sqrt(i));
    m = i - n*(n+1);
    am = abs(m);
    norm = sqrt((2 - (m == 0)) * fact(n-am) / fact(n+am));
    trig = select2(m < 0, cos(am*az), sin(am*az));
  };

  // associated Legendre function P_(k+m)^m (sin(el)),
  // without the Condon-Shortley phase
  alp(0, m) = dfact(m) * pow(cos(el), m);
  alp(1, m) = (2*m+1) * sin(el) * alp(0, m);
  alp(k, m) =
    ((2*(k+m)-1) * sin(el) * alp(k-1, m) - (k+2*m-1) * alp(k-2, m)) / k;

  // (2m-1)!!
  dfact(0) = 1.0;
  dfact(m) = (2*m-1) * dfact(m-1);
};
