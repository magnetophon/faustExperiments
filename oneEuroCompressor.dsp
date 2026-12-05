declare name "oneEuroCompressor";
declare version "0.1";
declare author "Bart Brouns";
declare license "AGPL-3.0-only";
declare copyright "2026 - 2026, Bart Brouns";

import("stdfaust.lib");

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

ioneEuroAttRel(attFcMin, attBeta, attFcDer, relFcMin, relBeta, relFcDer,x) =
  loop(x)~_
with {
  loop(prev,x) = fi.oneEuro(derivativeCutoff, beta, minCutoff,x)
  with {
  derivativeCutoff = select2(attacking,relFcDer,attFcDer);
  beta = select2(attacking,relBeta,attBeta);
  minCutoff = select2(attacking,relFcMin,attFcMin);
  attacking = x<prev;
};

};



detector(sidechainHP,att,rel) =
  fi.highpass(1,sidechainHP)
  : an.amp_follower_ar(0,rel)
  : si.onePoleSwitching(att, 0);

sidechainHP =
  detectorGroup(paramsGroup(
                   hslider("[%index] sidechain HP [scale:log][style:knob]", default, minX, maxX, stepsize)
                 ))
with {
  index = 8;
  default = 157;
  minX = 20;
  maxX = 3000;
  stepsize =  1;
};


thresh =
  gainComputerGroup(paramsGroup(
                       hslider("[0]threshold [style:knob][unit:dB]", -20, -42, 12, 0.1)
                     )):si.smoo;

strength =
  gainComputerGroup(paramsGroup(
                       hslider("[1] strength [style:knob][scale:log]", 1, 0.01, 5, 0.001)
                     )):si.smoo;

knee =
  gainComputerGroup(paramsGroup(
                       hslider("[3]knee [style:knob][unit:dB]", 12, 0, 42, 0.1)
                     )):si.smoo;

link =
  gainComputerGroup(paramsGroup(
                       hslider("[%index] link [style:knob]", default, minX, maxX, stepsize)
                     ))
with {
  index = 4;
  default = 0.5;
  minX = 0;
  maxX = 1;
  stepsize =  0.001;
};


detectorAtt =
  detectorGroup(paramsGroup(
                   hslider("[%index] attack  [scale:log][style:knob]", default, minX, maxX, stepsize)
                 ))
  - minX*0.5
with {
  index = 1;
  default = minAttack;
  minX = minAttack;
  maxX = 0.042;
  stepsize = minAttack;
};

detectorRel =
  detectorGroup(paramsGroup(
                   hslider("[%index] release [scale:log][style:knob]", default, minX, maxX, stepsize)
                 ))
with {
  index = 2;
  default = 0.013;
  minX = minAttack;
  maxX = 1;
  stepsize = minAttack;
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
maxCF = 200;
minCF = 0.001;
fps  = 15;
//hslider("FPS", 15, 5, 240, 1);
maxHold = 192000/fps;
meter_hold = ma.SR/fps; // assume 15 FPS
// use hold for meters, so we don't miss anything at low frame rate
useHold = 1;

attFcMin =
  attGroup(paramsGroup(
              hslider("[%index] att fc min [scale:log][style:knob]", default, minX, maxX, stepsize)
            ))
with {
  index = 2;
  default = 0.013;
  minX = minCF;
  maxX = maxCF;
  stepsize =  0.001;
};

attBeta =
  (attGroup(paramsGroup(
               hslider("[%index] att beta [scale:log][style:knob]", default, minX, maxX, stepsize)
             ))-(minCF*0.5))
  * 0.0005
with {
  index = 3;
  default = 0.303;
  minX = minCF;
  maxX = 1;
  stepsize =  0.001;
};

attFcDer =
  attGroup(paramsGroup(
              hslider("[%index] att fc der [scale:log][style:knob]", default, minX, maxX, stepsize)
            )
          )
with {
  index = 4;
  default = 13;
  minX = 0.42;
  maxX = maxCF;
  stepsize =  0.001;
};


relFcMin =
  relGroup(paramsGroup(
              hslider("[%index] rel fc min [scale:log][style:knob]", default, minX, maxX, stepsize)
            ))
with {
  index = 2;
  default = 0.013;
  minX = minCF;
  maxX = maxCF;
  stepsize =  0.001;
};

relBeta =
  (relGroup(paramsGroup(
               hslider("[%index] rel beta [scale:log][style:knob]", default, minX, maxX, stepsize)
            ))-(minCF*0.5))
* 0.0005
with {
  index = 3;
  default = 0.303;
  minX = minCF;
  maxX = 1;
  stepsize =  0.001;
};

relFcDer =
  relGroup(paramsGroup(
              hslider("[%index] rel fc der [scale:log][style:knob]", default, minX, maxX, stepsize)
            )
          )
with {
  index = 4;
  default = 13;
  minX = minCF;
  maxX = maxCF;
  stepsize =  0.001;
};
