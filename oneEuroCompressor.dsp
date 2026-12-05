declare name "oneEuroCompressor";
declare version "0.1";
declare author "Bart Brouns";
declare license "AGPL-3.0-only";
declare copyright "2026 - 2026, Bart Brouns";

import("stdfaust.lib");

// TODO: put the smoother before the gain_computer, cause the release is slow near 0 anyway, cause beta is small there
// attack keep as is?
//
// give derivative (actualy tracking error) an offset, so it always thinks we have some GR to do.
// strength pre-post switch
// use only pos error for att and neg for rel


process = oneEuroCompressor(si.bus(2));

oneEuroCompressor(ins) =
  ins<:
  (
    (
      compression_gain_db(thresh,detectorAtt,detectorRel,knee,sidechainHP, link, attFcMin, attBeta, attFcDer, relFcMin, relBeta, relFcDer, gcMeter,ins)
      : par(i, N, GRmeter:ba.db2linear)
    )
  , si.bus(N)
  )
  :groupMult(N)
with {
  N= outputs(ins);
};



compression_gain_db(thresh,detectorAtt,detectorRel,knee,sidechainHP, link, attFcMin, attBeta, attFcDer, relFcMin, relBeta, relFcDer, gcMeter,ins) =
  (ins)
  : par(i, N,
        detector(sidechainHP,
                 detectorAtt,detectorRel)
        : ba.linear2db
        : detectorMeterDB
        : gain_computer(1,thresh,knee)
       )
    <: (si.bus(N),(ba.parallelMin(N) <: si.bus(N))) : ro.interleave(N,2) : par(i,N,(it.interpolate_linear(link)))
  : par(i, N,
        gcMeter
        : oneEuroAttRel(attFcMin, attBeta, attFcDer, relFcMin, relBeta, relFcDer)*strength)
with {
  N = outputs(ins);
};

oneEuroAttRel(attFcMin, attBeta, attFcDer, relFcMin, relBeta, relFcDer) =
  loop~_
with {
  loop(prev,x) = fi.oneEuro(derivativeCutoff, beta, minCutoff, x)
  with {
  derivativeCutoff = select2(attacking,relFcDer,attFcDer);
  beta             = select2(attacking,relBeta,attBeta);
  minCutoff        = select2(attacking,relFcMin,attFcMin);
  attacking        = x<prev;
};
};



detector(sidechainHP,att,rel) =
  fi.highpass(1,sidechainHP)
  : an.amp_follower_ar(0,rel)
  : si.onePoleSwitching(att, 0);



gain_computer(strength,thresh,knee,level) =
  select3((level>(thresh-(knee/2)))+(level>(thresh+(knee/2))),
          0,
          ((level-thresh+(knee/2)) : pow(2)/(2*max(ma.EPSILON,knee))),
          (level-thresh))
  : max(0)*-strength;

holdMinMeter(0,meter) = meter;
holdMinMeter(1,meter) =
  attach(_<:(_,(ba.slidingMin(meter_hold,maxHold):meter)));
holdMaxMeter(0,meter) = meter;
holdMaxMeter(1,meter) =
  attach(_<:(_,(ba.slidingMax(meter_hold,maxHold):meter)));

detectorMeterDB =
  detectorGroup(metersGroup(
                   holdMaxMeter(useHold,
                                hbargraph("[1] detector [unit:dB]", -60, 0)
                               )));

GRmeter =
  holdMinMeter(useHold,
               hbargraph("GR [unit:dB]", -48, 0));

gcMeter =
  gainComputerGroup(metersGroup(
                       holdMinMeter(useHold,
                                    hbargraph("[1] gain Computer [unit:dB]", -42, 0))));

groupOp(N,op) = ro.interleave(N,2) : par(i,N,op);
groupMult(N) = groupOp(N,*);
groupAdd(N) = groupOp(N,+);


minAttack = 0.00042;
maxCF = 303;
minCF = 0.0004999;
fps  = 15;
maxHold = 192000/fps;
meter_hold = ma.SR/fps; // assume 15 FPS
// use hold for meters, so we don't miss anything at low frame rate
useHold = 1;


sidechainHP =
  detectorGroup(paramsGroup(
                   hslider("[%index] sidechain HP [scale:log][style:knob][unit:Hz]", default, minX, maxX, stepsize)
                 ))
  // TODO: do we need smoo?
with {
  index = 0;
  default = 157;
  minX = 2;
  maxX = 20000;
  stepsize =  1;
};

detectorAtt =
  detectorGroup(paramsGroup(
                   hslider("[%index] attack  [scale:log][style:knob]", default, minX, maxX, stepsize)
                 ))
  - minX
with {
  index = 1;
  default = minX;
  minX = minAttack;
  maxX = 0.042;
  stepsize = minAttack;
};

detectorRel =
  detectorGroup(paramsGroup(
                   hslider("[%index] release [scale:log][style:knob]", default, minX, maxX, stepsize)
                 ))
  - minX
with {
  index = 2;
  default = minX;
  minX = minAttack;
  maxX = 0.404;
  stepsize = minAttack;
};

thresh =
  gainComputerGroup(paramsGroup(
                       hslider("[%index] threshold [style:knob][unit:dB]", default, minX, maxX, stepsize)
                     )):si.smoo
with  {
  index = 0;
  default = -21;
  minX = -42;
  maxX = 13;
  stepsize =  0.001;
};

strength =
  gainComputerGroup(paramsGroup(
                       hslider("[%index] strength [style:knob][scale:log]", default, minX, maxX, stepsize)
                     )):si.smoo
                        -minX
with  {
  index = 1;
  default = 0.78;
  minX = stepsize*0.4999;
  maxX = 5;
  stepsize =  0.01;
};

knee =
  gainComputerGroup(paramsGroup(
                       hslider("[%index] knee [style:knob][unit:dB]", default, minX, maxX, stepsize)
                     )):si.smoo
with  {
  index = 2;
  default = 0;
  minX = 0;
  maxX = 42;
  stepsize =  0.1;
};


link =
  gainComputerGroup(paramsGroup(
                       hslider("[%index] link [style:knob]", default, minX, maxX, stepsize)
                     ))
with  {
  index = 3;
  default = 1;
  minX = 0;
  maxX = 1;
  stepsize =  0.001;
};

attFcMin =
  attGroup(paramsGroup(
              hslider("[%index] att fc min [scale:log][style:knob]", default, minX, maxX, stepsize)
            ))
  - minX
with {
  index = 0;
  default = minX;
  minX = minAttack;
  maxX = maxCF;
  stepsize =  0.001;
};

attBeta =
  (attGroup(paramsGroup(
               hslider("[%index] att beta [scale:log][style:knob]", default, minX, maxX, stepsize)
             ))-minX)
  // NOTE: much bigger than release!
  * 0.005
with {
  index = 1;
  default = 0.303;
  minX = minAttack;
  maxX = 1;
  stepsize =  0.001;
};

attFcDer =
  attGroup(paramsGroup(
              hslider("[%index] att fc der [scale:log][style:knob]", default, minX, maxX, stepsize)
            )
          )
  - minX
with {
  index = 2;
  default = 42;
  minX = minAttack;
  maxX = 909;
  stepsize =  0.001;
};


relFcMin =
  relGroup(paramsGroup(
              hslider("[%index] rel fc min [scale:log][style:knob]", default, minX, maxX, stepsize)
            ))-minX
with {
  index = 0;
  default = minX;
  minX = minAttack;
  maxX = 42;
  stepsize =  0.001;
};

relBeta =
  (relGroup(paramsGroup(
               hslider("[%index] rel beta [scale:log][style:knob]", default, minX, maxX, stepsize)
             ))-minX)
  * 0.00025
with {
  index = 1;
  default = 0.042;
  minX = minAttack;
  maxX = 1;
  stepsize =  0.001;
};

relFcDer =
  relGroup(paramsGroup(
              hslider("[%index] rel fc der [scale:log][style:knob]", default, minX, maxX, stepsize)
            )
          )
  - minX
with {
  index = 2;
  default = 6.9;
  minX = minAttack;
  maxX = 42;
  stepsize =  0.001;
};

mainGroup(x) = vgroup("[0]",x);
inputGroup(x) = mainGroup(hgroup("[0] input", x));
smootherGroup(x) = mainGroup(hgroup("[1] smoother", x));
outGroup(x) = mainGroup(hgroup("[2] output", x));

detectorGroup(x) = inputGroup(vgroup("[0]detector", x));
gainComputerGroup(x) = inputGroup(vgroup("[1]gain computer", x));
attGroup(x) = smootherGroup(vgroup("[2]attack", x));
relGroup(x) = smootherGroup(vgroup("[3]release", x));
limiterGroup(x) = outGroup(metersGroup(paramsGroup(hgroup("[4]limiter", x))));
saturatorGroup(x) = outGroup(satMixGroup(paramsGroup(hgroup("[5]saturator", x))));
mixerGroup(x) = outGroup(satMixGroup(paramsGroup(hgroup("[6]mixer", x))));

paramsGroup(x) = hgroup("[0]", x);
metersGroup(x) = vgroup("[1]", x);

satMixGroup(x) = vgroup("[9]", x);
