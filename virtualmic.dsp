declare name "virtualMic";
declare version "0.1";
declare author "Bart Brouns";
declare license "AGPL-3.0-only";
declare copyright "2026, Bart Brouns";
import("stdfaust.lib");


process = virtualMic1;

// First-order virtual microphone.
// Input: AmbiX (ACN channel order W,Y,Z,X with SN3D normalisation).


virtualMic1(w, y, z, x) =
  w*gW + y*gY + z*gZ + x*gX
with {
  deg2rad = ma.PI/180;

  az = hslider("[0]azimuth [unit:deg] [style:knob]", 0, -180, 180, 0.1) * deg2rad;
  el = hslider("[1]elevation [unit:deg] [style:knob]", 0, -90, 90, 0.1) * deg2rad;
  // 0   = omni
  // 0.5 = cardioid
  // 1   = hypercardioid (most directional)
  // 2   = figure-8
  pattern = hslider("[2]pattern [style:knob]", 0.5, 0, 2, 0.01);
  // share of the directional (dipole) part
  p = min(pattern, 0.5 + 0.25*pattern);

  // Smooth the gains, not the angles, so the +/-180 degree wrap doesn't sweep.
  gW = 1 - p : si.smoo;
  gY = p * sin(az) * cos(el) : si.smoo;
  gZ = p * sin(el) : si.smoo;
  gX = p * cos(az) * cos(el) : si.smoo;

};


// Second-order virtual microphone.
// Input: AmbiX (ACN channel order, SN3D normalisation), 9 channels.

// smooth the gains, not the angles, so the +/-180 degree wrap doesn't sweep
virtualMic2 =
  si.bus(9), (gains : par(i, 9, si.smoo)) : ro.interleave(9, 2) : par(i, 9, *) :> _
with {
  deg2rad = ma.PI/180;

  az = hslider("[0]azimuth [unit:deg] [style:knob]", 0, -180, 180, 0.1) * deg2rad;
  el = hslider("[1]elevation [unit:deg] [style:knob]", 0, -90, 90, 0.1) * deg2rad;
  // 0    = omni
  // 0.25 = first-order cardioid
  // 0.5  = second-order cardioid
  // 0.75 = max-rE (small rear lobes)
  // 1    = second-order hypercardioid (maximum directivity)
  // 2    = figure-8 (first order)
  pattern = hslider("[2]pattern [style:knob]", 0.5, 0, 2, 0.01);

  // piecewise linear interpolation between the six patterns
  morph(v0, v1, v2, v3, v4, v5) =
    v0*hat(0) + v1*hat(1) + v2*hat(2) + v3*hat(3) + v4*hat(4) + v5*hat(5)
  with {
    // steps of 0.25 up to hypercardioid, then one long fade from 1 to 2
    pos = min(4*pattern, pattern + 3);
    hat(i) = max(0, 1 - abs(pos - i));
  };

  // weight per ambisonic degree; a0+a1+a2 = 1, so the on-axis gain is 1
  r = sqrt(3/5);
  n = 3 + 3*r;
  a0 = morph(1, 0.5, 1/3, 1/n,   1/9, 0);
  a1 = morph(0, 0.5, 1/2, 3*r/n, 1/3, 1);
  a2 = morph(0, 0,   1/6, 2/n,   5/9, 0);

  // SN3D spherical harmonics in the look direction, in ACN order
  h = sqrt(3)/2;
  gains =
    a0,
    a1 * sin(az)*cos(el),
    a1 * sin(el),
    a1 * cos(az)*cos(el),
    a2 * h*sin(2*az)*cos(el)*cos(el),
    a2 * h*sin(az)*sin(2*el),
    a2 * (3*sin(el)*sin(el) - 1)/2,
    a2 * h*cos(az)*sin(2*el),
    a2 * h*cos(2*az)*cos(el)*cos(el);

};

