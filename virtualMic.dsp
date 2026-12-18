declare name "virtualMic";
declare version "0.13";
declare author "Bart Brouns";
declare license "AGPL-3.0-only";
declare copyright "2026, Bart Brouns";
import("stdfaust.lib");

// TODO:
// add crossfade loudness/direction

// multitrack version: track within angle range:
// waveshaper on error: small errors as usual, big errors go to 0 as they represent a different source
// auto-ignore: put a null in the direction of the other source.

// ambisonic order, 1 or higher
order = 3;

// 0: mono output, the virtual mic
// 1: ambisonic output (same order and format as the input), with every
//    direction weighted by the pattern of the virtual mic.
//    Needs virtualMicGaunt.lib for the same order, make it with
//    virtualMicGaunt.sh
ambisonicOut = 1;

// only loaded when ambisonicOut = 1
gaunt = library("virtualMicGaunt.lib");


process = virtualMic(order);


// Virtual microphone of order N.
// Input: AmbiX (ACN channel order, SN3D normalisation), (N+1)^2 channels.
// Output: mono, or AmbiX of the same order (see ambisonicOut).
// Steering is either manual, or follows the estimated direction of arrival:
// aiming the mic at the source or away from it, or putting a null of the
// pattern on it.

virtualMic(N) =
  si.bus(nch) <: direction, si.bus(nch) : mic
with {
  nch = (N+1)*(N+1);
  deg2rad = ma.PI/180;
  rad2deg = 180/ma.PI;

  // ---- steering -----------------------------------------------------------
  steering = nentry("[0]steering [style:radio{'manual':0;'steer at':1;'steer away':2;'null source':3}]",
                    0, 0, 3, 1);
  manual = steering == 0;

  // manual: the look direction
  // null source: the preferred look direction
  // The source is in the null when the look direction is nullAngle away from
  // it. That is a whole cone of directions: take the one closest to the
  // manual azimuth and elevation.
  // With cardioids (null at 180 degrees) they have no effect.
  manualAz = hslider("[1]azimuth [unit:deg] [style:knob]", 0, -180, 180, 0.1) * deg2rad;
  manualEl = hslider("[2]elevation [unit:deg] [style:knob]", 0, -90, 90, 0.1) * deg2rad;

  // nch inputs -> azimuth and elevation in radians
  direction =
    si.bus(nch) <: intensity(0), intensity(1), intensity(2),
    ba.selector(0, nch)
    <: steerPath, meterPath
                  : meters;

  steerPath(ix, iy, iz, w) =
    source(ix, iy, iz) : oneEuro3(manual, conf) : steer
  with {
    d = directness(ix, iy, iz, w)
        : hbargraph("v:[8]input/[2]directness", 0, 1);
    conf = d>dirThres;
  };

  meterPath(ix, iy, iz, w) =
    (ix, iy, iz) : oneEuro3(1, 1) : inputDirection;

  directness(ix, iy, iz, w) =
    (ix, iy, iz, w*w) : (lp, lp, lp, lp) : ratio
  with {
    lp = lowpass(dCutoff);
    ratio(x, y, z, energy) =
      length3(x, y, z) / (N*(N+1)/2 * max(1e-12, energy))
      : min(1);
  };

  // what gets filtered: the intensity vector, or the manual direction
  source(ix, iy, iz) =
    select2(manual, ix, level * cos(manualEl) * cos(manualAz)),
    select2(manual, iy, level * cos(manualEl) * sin(manualAz)),
    select2(manual, iz, level * sin(manualEl))
    
  with {
    // Give the manual vector the size of the intensity, so the filter state
    // has the right scale after switching modes.
    level = length3(ix, iy, iz) : lowpass(dCutoff) : max(1e-9);
  };

  steer(ix, iy, iz) =
    ba.selectn(4, steering, sourceAz, sourceAz, sourceAz + ma.PI, nullAz),
    ba.selectn(4, steering, sourceEl, sourceEl, 0 - sourceEl, nullEl)
  with {
    sourceAz = azimuth(ix, iy);
    sourceEl = elevation(ix, iy, iz);

    // s: source, d: manual direction, p: part of d perpendicular to s
    // see comment above manualAz slider
    sx = cos(sourceEl) * cos(sourceAz);
    sy = cos(sourceEl) * sin(sourceAz);
    sz = sin(sourceEl);
    dx = cos(manualEl) * cos(manualAz);
    dy = cos(manualEl) * sin(manualAz);
    dz = sin(manualEl);
    dot = dx*sx + dy*sy + dz*sz;
    // the small horizontal bias decides when d is (anti)parallel to s
    bias = 0.001;
    px = dx - dot*sx - bias*sin(sourceAz);
    py = dy - dot*sy + bias*cos(sourceAz);
    pz = dz - dot*sz;
    plen = sqrt(px*px + py*py + pz*pz) : max(1e-9);

    lx = cos(nullAngle)*sx + sin(nullAngle)*px/plen;
    ly = cos(nullAngle)*sy + sin(nullAngle)*py/plen;
    lz = cos(nullAngle)*sz + sin(nullAngle)*pz/plen;
    nullAz = atan2(ly, lx);
    nullEl = atan2(lz, sqrt(lx*lx + ly*ly));
  };

  // ---- meters -------------------------------------------------------------
  // input: the detected direction of arrival, in every steering mode
  // virtual mic: the look direction, so the axis of the pattern
  azimuth(x, y) = atan2(y, x);
  elevation(x, y, z) = atan2(z, sqrt(x*x + y*y));

  inputDirection(x, y, z) =
    (azimuth(x, y) * rad2deg
     : hbargraph("v:[8]input/[0]azimuth [unit:deg]", -180, 180)),
    (elevation(x, y, z) * rad2deg
     : hbargraph("v:[8]input/[1]elevation [unit:deg]", -90, 90));

  // az and el in radians pass through; attach keeps the meters alive
  meters(az, el, inAz, inEl) =
    attach(attach(az, inAz),
           az * rad2deg : wrap
           : hbargraph("v:[9]virtual mic/[0]azimuth [unit:deg]", -180, 180)),
    attach(attach(el, inEl),
           el * rad2deg
           : hbargraph("v:[9]virtual mic/[1]elevation [unit:deg]", -90, 90))
  with {
    // "steer away" adds 180 degrees: bring it back into -180..180
    wrap(a) = a - 360 * floor((a + 180) / 360);
  };

  // ---- largest null -------------------------------------------------------
  // The angle from the look axis, in radians, around which the pattern stays
  // quietest: the lowest mean power within +/- nullWidth degrees. That favours
  // wide, deep nulls, which forgive errors in the direction estimate.
  // It only depends on the pattern, so it is looked up in a table with one
  // entry per step of the pattern slider, computed when the DSP starts.
  // The table holds every step of every search, and the answer of each search
  // is its last value. (A second, shorter table filled from this one would be
  // smaller, but Faust 2.70 never fills the inner table of such a pair.)
  nullAngle =
    rdtable(nrPatterns*searchLen, search, patternNr*searchLen + searchLen - 1)
  with {
    patternNr = int(pattern/patternStep + 0.5) : max(0) : min(nrPatterns-1);
  };

  patternStep = 0.01;
  nrPatterns = 126;
  nullWidth = 10;
  // how far from the quietest degree to look for a zero crossing, in degrees
  reach = 6;
  nrBisections = 20;
  // one search takes: 181 angles, 2 bracket ends, and the bisections
  searchLen = 181 + 2 + nrBisections;

  // One angle per sample. First find the quietest whole degree. If the pattern
  // crosses zero near it, pin down the crossing by bisection.
  search = loop ~ si.bus(5) : (!, !, !, _, _) :> *(0.5*deg2rad)
  with {
    t = ba.time % searchLen;
    pat = int(ba.time / searchLen) * patternStep;

    // the pattern's response at angle x (degrees)
    level(x) = sum(n, N+1, weightAt(pat, n) * legendre(n, cos(x*deg2rad)));
    power(x) = level(x) * level(x);
    cost = sum(k, 2*nullWidth+1, power(t + k - nullWidth));

    // state: lowest cost, its angle, level at the lower end, the bracket
    loop(bestCost, best, vlo, lo, hi) =
      select2(better, bestCost, cost),
      select2(better, best, t),
      select2(t == 181, vlo, v),
      ba.if(t == 182, ba.if(crossing, best - reach, best),
            ba.if((t > 182) & same, x, lo)),
      ba.if(t == 182, ba.if(crossing, best + reach, best),
            ba.if((t > 182) & (same == 0), x, hi))
    with {
      better = (t == 0) | ((t < 181) & (cost < bestCost));
      // the angle to probe: both ends of the bracket, then its middle
      x = ba.if(t == 181, best - reach, ba.if(t == 182, best + reach, 0.5*(lo+hi)));
      v = level(x);
      same = v*vlo > 0;
      // the threshold keeps rounding noise from counting as a zero crossing
      crossing = (v*vlo < 0) & (min(abs(v), abs(vlo)) > 0.00001);
    };
  };

  // ---- autorotate ---------------------------------------------------------
  // Rotates the ambisonic output, moving whatever is in the look direction:
  //  1: to the front
  // -1: to the back
  //  0: no rotation
  // Values in between go that fraction of the way.
  autorotate = hslider("[5]autorotate [style:knob]", 0, -1, 1, 0.001) : si.smoo;

  // az and el are the look direction.
  // autorotate > 0: turn it towards the front, then level it.
  // autorotate < 0: the shortest way to the back, so the centre goes
  //                 overhead and the sides go round the side.
  // Only one of the two does anything at a time, the other is the identity.
  rotate(az, el) = toFront : toBack
  with {
    front = max(autorotate, 0);
    back = max(0 - autorotate, 0);

    toFront =
      yaw(front * wrap(0 - az))
      : tilt(0 - front * el);

    // A rotation about an axis in the y-z plane, by the angle phi.
    // Axis = look direction x back = (0, -dz, dy). The bias on dz decides
    // which way to go when the look direction is exactly in front.
    toBack =
      yaw(0 - ma.PI/2) : tilt(0 - gamma) : yaw(phi) : tilt(gamma) : yaw(ma.PI/2)
    with {
      dx = cos(el) * cos(az);
      dy = cos(el) * sin(az);
      dz = sin(el);
      bias = 0.001;
      // angle of the rotation axis from the y axis, towards z
      psi = atan2(dy, 0 - (dz + bias));
      // the rotation that turns the z axis onto the rotation axis
      gamma = psi - ma.PI/2;
      // angle between the look direction and the back
      theta = acos(max(-1, min(1, 0 - dx)));
      phi = back * theta;
    };

    // into -pi..pi: the shortest way round, which matters when scaling it
    wrap(x) = x - 2*ma.PI * floor((x + ma.PI) / (2*ma.PI));
  };

  // rotate around the vertical axis: mixes the channels with index m and -m
  yaw(a) = si.bus(nch) <: par(i, nch, row(i))
  with {
    row(i) =
      (ba.selector(i, nch) : *(smooth(cos(m*a)))),
      (ba.selector(i - 2*m, nch) : *(smooth(sin(m*a)))) : -
    with {
      m = index(i);
    };
    // smoothing the coefficients, not the angle, so wrapping is harmless
    smooth = si.smooth(ba.tau2pole(0.002));
  };

  // tilt the front upwards by e: a rotation around the left-right axis,
  // done as a yaw in a coordinate system with the y and z axes swapped
  tilt(e) = swapYZ : yaw(0 - e) : swapYZ;

  // the fixed rotation (x, y, z) -> (-x, z, y), which is its own inverse
  swapYZ = si.bus(nch) <: par(i, nch, row(i))
  with {
    // only channels of the same degree n mix
    row(i) =
      si.bus(nch) <: par(k, 2*n+1, ba.selector(n*n+k, nch) : *(swapGain(i, n*n+k)))
      :> _
    with {
      n = degree(i);
    };
  };

  // Wigner small-d matrix at 90 degrees, converted to real spherical harmonics
  swapGain(i, j) = nonZero * sign * norm0(p) * norm0(q) * wigner
  with {
    n = degree(i);
    a = index(i);
    b = index(j);
    p = abs(a);
    q = abs(b);
    nonZero = (((n-p) % 2) == (b < 0)) & (((n-q) % 2) == (a < 0));
    sign = 1 - 2 * (int((p + q + (b >= 0)) / 2) % 2);
    norm0(k) = select2(k == 0, 1, sqrt(0.5));
    wigner =
      sum(s, n+1,
          valid(s) * (1 - 2*((p-q+s+2*n) % 2))
          / (f(n+q-s) * f(s) * f(n-p-s) * f(p-q+s)))
      * sqrt(f(n+p) * f(n-p) * f(n+q) * f(n-q)) * 2 / (1 << n);
    valid(s) = (s <= n+q) & (s <= n-p) & (s >= q-p);
    f(k) = fact(max(0, k));
  };

  // ---- virtual microphone -------------------------------------------------
  // inputs: azimuth, elevation, nch ambisonic channels
  mic(az, el) = output(ambisonicOut)
  with {
    // mono: the dot product of the input with the gains
    output(0) =
      si.bus(nch), par(i, nch, g(i))
                   : ro.interleave(nch, 2) : par(i, nch, *) :> _;

    // Ambisonic output: the sound field times the pattern, projected back
    // onto the degrees 0..N. In the spherical harmonic domain that is
    //   y_i = sum(j, sum(c, (2*n_j+1) * G(i,j,c) * g_c * x_j))
    // with G(i,j,c) the Gaunt coefficients of virtualMicGaunt.lib. Only the
    // non-zero ones are in there. This is the same as decoding to enough
    // virtual speakers, weighting them and encoding again, but cheaper.
    // The product of the pattern (order N) and the sound field (order N) has
    // order 2N, which is cut off at N. So W is exactly the mono mic, and the
    // higher degrees are approximate.
    output(1) = ambisonic(gaunt.gauntOrder == N) : rotate(az, el)
    with {
      // a short compile error, if the library was made for another order
      ambisonic(1) =
        par(j, nch, *(2*degree(j)+1)), par(i, nch, g(i))
                                       <: par(i, nch, gaunt.gauntRow(i));
    };

    // the angles are already filtered; this only hides the jumps when
    // switching the steering mode
    g(i) = gain(i) : si.smooth(ba.tau2pole(0.002));

    // look direction: the spherical harmonics in that direction
    gain(i) = outWeight(degree(i)) * sh(i, sin(el), cos(el), az);
  };

  // SN3D spherical harmonic, ACN index i = n*(n+1) + m
  // s and c are the sine and cosine of the elevation
  sh(i, s, c, az) = norm(i) * alp(n-am, am, s, c) * trig(m, az)
  with {
    n = degree(i);
    m = index(i);
    am = abs(m);
  };

  norm(i) = sqrt((2 - (m == 0)) * fact(n-am) / fact(n+am))
  with {
    n = degree(i);
    m = index(i);
    am = abs(m);
  };

  trig(m, az) = select2(m < 0, cos(abs(m)*az), sin(abs(m)*az));

  // associated Legendre function P_(k+m)^m (s), with c = sqrt(1-s^2),
  // without the Condon-Shortley phase
  alp(0, m, s, c) = dfact(m) * pow(c, m);
  alp(1, m, s, c) = (2*m+1) * s * alp(0, m, s, c);
  alp(k, m, s, c) =
    ((2*(k+m)-1) * s * alp(k-1, m, s, c) - (k+2*m-1) * alp(k-2, m, s, c)) / k;

  // (2m-1)!!
  dfact(0) = 1.0;
  dfact(m) = (2*m-1) * dfact(m-1);

  // ---- pattern: one weight per ambisonic degree n -------------------------
  // The on-axis response is sum(a_n * P_n(cos(angle))), and the weights of
  // every pattern add up to 1, so the on-axis gain is always 1.

  // 0        = omni
  // k/(2N)   = cardioid of order k, for k = 1..N
  // 0.75     = max-rE of order N (small rear lobes)
  // 1        = hypercardioid of order N (maximum directivity)
  // 1.25     = figure-8 (first order)
  pattern = hslider("[3]pattern [style:knob]", 0.5, 0, 1.25, patternStep);

  // position in the list of patterns:
  // 0..N = omni and cardioids, N+1 = max-rE, N+2 = hypercardioid, N+3 = figure-8
  posOf(p) = 2*N*min(p, 0.5) + 4*max(0, p - 0.5);

  weight(n) = weightPos(posOf(pattern), n);

  weightPos(pos, n) =
    sum(k, N+1, cardioid(k, n) * hat(k))
    + maxre(n) * hat(N+1)
    + hyper(n) * hat(N+2)
    + (n == 1) * hat(N+3)
  with {
    hat(j) = max(0, 1 - abs(pos - j));
  };

  // weightAt is still used by the null search
  weightAt(p, n) = weightPos(posOf(p), n);

  // complement: everything the mic leaves out, omni minus mic. The response
  // has a null on the look axis.
  // The omni part of the pattern has an empty complement, so it is left out
  // and the rest is renormalised. Without that, the complement would fade
  // to silence when the pattern goes to omni. Now it ends up as a cardioid
  // facing backwards. The clamp avoids 0/0 at exactly omni.
  complement = hslider("[4]complement [style:knob]", 0, 0, 1, 0.001);

  compWeight(n) = ((n == 0) - weightPos(pc, n)) / min(pc, 1)
  with {
    pc = max(posOf(pattern), 0.001);
  };

  // smoothed to avoid zipper noise from the pattern and complement sliders
  outWeight(n) =
    it.interpolate_linear(complement, weight(n), compWeight(n)) : si.smoo;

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
  rE = cos(0.75*ma.PI / (N+1.5)) : seq(i, 4, newton(N+1));
  // one Newton step towards a root of P_L
  newton(L, x) = x - p * (x*x - 1) / (L * (x*p - legendre(L-1, x)))
  with {
    p = legendre(L, x);
  };

  // ---- direction of arrival -----------------------------------------------
  // Every degree n is correlated with degree n-1. For a single source in the
  // unit direction u this gives, summed over the channels of that pair:
  //   sum(coef * lower * upper) = n * u * W^2

  // One Euro filter (https://gery.casiez.net/1euro/) on the intensity vector,
  // after fi.oneEuro by David Braun (MIT license). Differences:
  // - the three axes share one cutoff, so the vector is not bent towards the
  //   fastest axis, and there is no wrap at +/-180 degrees
  // - "speed" is the distance (0..2) between the directions of the slowly
  //   averaged input and of the output, so beta does not depend on the level
  // - with freq and beta both at 0 the output is held exactly
  // - in manual mode it filters the manual direction, with a fixed cutoff
  //   (a second instance keeps filtering the input, for its meters)

  // knob 0..1 -> 0..10 Hz, with most of the travel at the slow end
  hz(k) = 10*k*k*k;
  freq = hslider("[6]freq [style:knob]", 0, 0, 1, 0.001) : hz;
  beta = hslider("[7]beta [style:knob]", 1, 0, 1, 0.001) : hz;
  // cutoff of the speed estimate of the One Euro filter, in Hz
  dCutoff = hslider("[8]dCutoff [scale:log] [style:knob]", 3, 1, 100, 0.001);
  dirThres = hslider("[9]dir threshold [scale:log] [style:knob]", 0.02, 0.00049, 1, 0.001);

  // one-pole lowpass with a time-varying cutoff in Hz; 0 Hz holds
  lowpass(fc, x) = loop ~ _
  with {
    w = 2*ma.PI*fc;
    loop(y) = y + w/(w + ma.SR) * (x - y);
  };

  length3(x, y, z) = sqrt(x*x + y*y + z*z);

  oneEuro3(isManual, gate, x, y, z) = loop ~ si.bus(3)
  with {
    ax = lowpass(dCutoff, x);
    ay = lowpass(dCutoff, y);
    az = lowpass(dCutoff, z);
    alen = length3(ax, ay, az) : max(1e-12);

    loop(hx, hy, hz) = track(hx, x), track(hy, y), track(hz, z)
    with {
      hlen = length3(hx, hy, hz) : max(1e-12);
      speed = length3(ax/alen - hx/hlen, ay/alen - hy/hlen, az/alen - hz/hlen);
      w = 2*ma.PI * gate * (freq + beta*speed);

      // manual: the same coefficient as si.smoo
      c = select2(isManual, w/(w + ma.SR), 44.1/ma.SR);
      track(h, v) = h + c * (v - h);
    };
  };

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
