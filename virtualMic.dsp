declare name "virtualMic";
declare version "0.5";
declare author "Bart Brouns";
declare license "AGPL-3.0-only";
declare copyright "2026, Bart Brouns";
import("stdfaust.lib");

// ambisonic order, 1 or higher
order = 3;

// averaging time of the direction estimate for automatic steering, in seconds
tau = 0.3;

process = virtualMic(order);


// Virtual microphone of order N.
// Input: AmbiX (ACN channel order, SN3D normalisation), (N+1)^2 channels.
// Steering is manual, towards the estimated direction of arrival, or away from it.

virtualMic(N) =
  si.bus(nch) <: direction, si.bus(nch) : mic
with {
  nch = (N+1)*(N+1);
  deg2rad = ma.PI/180;
  rad2deg = 180/ma.PI;

  // ---- steering -----------------------------------------------------------
  // 0 = manual, 1 = towards the source, 2 = the opposite direction
  steering = nentry(
    "[0]steering [style:menu{'manual':0;'automatic':1;'steer away':2}]",
    0, 0, 2, 1);

  // only used when steering manually
  manualAz = hslider("[1]azimuth [unit:deg] [style:knob]", 0, -180, 180, 0.1) * deg2rad;
  manualEl = hslider("[2]elevation [unit:deg] [style:knob]", 0, -90, 90, 0.1) * deg2rad;

  // nch inputs -> azimuth and elevation in radians
  direction =
    si.bus(nch) <: (intensity(0) : avg), (intensity(1) : avg), (intensity(2) : avg)
    : steer;

  steer(ix, iy, iz) =
    select3(steering, manualAz, sourceAz, sourceAz + ma.PI),
    select3(steering, manualEl, sourceEl, 0 - sourceEl)
  with {
    // the meters show the detected direction, also when steering manually
    sourceAz = atan2(iy, ix) * rad2deg
      : hbargraph("[4]source azimuth [unit:deg]", -180, 180) : *(deg2rad);
    sourceEl = atan2(iz, sqrt(ix*ix + iy*iy)) * rad2deg
      : hbargraph("[5]source elevation [unit:deg]", -90, 90) : *(deg2rad);
  };

  // ---- virtual microphone -------------------------------------------------
  // inputs: azimuth, elevation, nch ambisonic channels
  mic(az, el) =
    // smooth the gains, not the angles, so the +/-180 degree wrap doesn't sweep
    si.bus(nch), par(i, nch, gain(i) : si.smoo)
    : ro.interleave(nch, 2) : par(i, nch, *) :> _
  with {
    // look direction: SN3D spherical harmonics, ACN index i = n*(n+1) + m
    gain(i) = weight(n) * norm * alp(n-am, am) * trig
    with {
      n = degree(i);
      m = index(i);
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

  // ---- pattern: one weight per ambisonic degree n -------------------------
  // The on-axis response is sum(a_n * P_n(cos(angle))), and the weights of
  // every pattern add up to 1, so the on-axis gain is always 1.

  // 0        = omni
  // k/(2N)   = cardioid of order k, for k = 1..N
  // 0.75     = max-rE of order N (small rear lobes)
  // 1        = hypercardioid of order N (maximum directivity)
  // 1.25     = figure-8 (first order)
  pattern = hslider("[3]pattern [style:knob]", 0.5, 0, 1.25, 0.01);

  // position in the list of patterns:
  // 0..N = omni and cardioids, N+1 = max-rE, N+2 = hypercardioid, N+3 = figure-8
  pos = 2*N*min(pattern, 0.5) + 4*max(0, pattern - 0.5);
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

  // ---- direction of arrival -----------------------------------------------
  // Every degree n is correlated with degree n-1. For a single source in the
  // unit direction u this gives, summed over the channels of that pair:
  //   sum(coef * lower * upper) = n * u * W^2
  avg = si.smooth(ba.tau2pole(tau));

  // d: 0 = x, 1 = y, 2 = z
  // Each upper channel j only couples to one or two lower channels, so only
  // those are wired up, which keeps high orders quick to compile.
  intensity(d) = si.bus(nch) <: par(j, nch, term(d, j)) :> _;

  term(d, j) =
    si.bus(nch)
    <: ba.selector(j, nch), (si.bus(nch) <: partner(-1), partner(1) :> _)
    : *
  with {
    n = degree(j);
    m = index(j);
    sigma = 1 - 2*(m < 0);
    // index m of the partner in degree n-1
    pm(s) = select2(d == 2, (1 - 2*(d == 1)) * sigma * (abs(m) + s), m);
    valid(s) = (abs(pm(s)) < n) * ((d != 2) | (s == 1));
    i(s) = valid(s) * ((n-1)*n + pm(s));
    partner(s) = ba.selector(i(s), nch) : *(valid(s) * coef(d, i(s), j));
  };

  // ACN index = n*(n+1) + m
  degree(i) = int(sqrt(i));
  index(i) = i - degree(i)*(degree(i)+1);

  // coupling between channel i (lower degree) and channel j (upper degree)
  coef(d, i, j) = (degree(j) == degree(i) + 1) * axis(d)
  with {
    n = degree(j);
    a = abs(index(i));
    k = abs(index(j));
    sin_i = index(i) < 0;
    sin_j = index(j) < 0;

    // neighbouring |m|: used by x and y
    up = (k == a+1) * sqrt((n+a) * (n+a+1));
    down = (k == a-1) * sqrt(max(0, (n-a) * (n-a+1)));
    scale = select2((a == 0) | (k == 0), 0.5, sqrt(0.5));

    axis(0) = (sin_i == sin_j) * scale * (up - down);
    axis(1) = (sin_i != sin_j) * scale * (up + down) * (2*sin_j - 1);
    axis(2) = (index(i) == index(j)) * sqrt(max(0, n*n - a*a));
  };
};
