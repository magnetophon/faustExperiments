import("stdfaust.lib");

declare name "Sigma Gain-Control Compressor";
declare version "0.1";

// Controls
thresholdDb = hslider("Threshold [dB]", -18, -60, 0, 0.1);
ratio = hslider("Ratio", 4, 1, 20, 0.1);
kneeDb = hslider("Knee [dB]", 6, 0, 18, 0.1);
makeupDb = hslider("Makeup [dB]", 0, -12, 24, 0.1);

detAttackMs = hslider("Detector Attack [ms]", 1, 0.05, 20, 0.05);
detReleaseMs = hslider("Detector Release [ms]", 80, 5, 1000, 1);

grAttackMs = hslider("GR Attack [ms]", 10, 0.1, 100, 0.1);
grReleaseMs = hslider("GR Release [ms]", 120, 5, 2000, 1);

// --------------------------------------------------
// Molot's nonlinear diode function
// --------------------------------------------------

diode(x) = (x>0.025)*x+(x<=0.025)*(0.025*t9*p)
    with {
        t = max(0.0, min(1.0, x/0.025));
        t2 = t*t;
        t4 = t2*t2;
        t8 = t4*t4;
        t9 = t8*t;

        p = 6435.0+t*(-40040.0+t*(108108.0+t*(-163800.0+t*(150150.0+t*(-83160.0+t*(25740.0-3432.0*t))))));
    };

// --------------------------------------------------
// Sigmoid gain-reduction envelope
// --------------------------------------------------

sigmaNext(state, targetGR, fa, fr) = state+fa*diode(targetGR-state)+fr*(targetGR-state);

// Faust feedback supplies the one-sample delay.
sigmaGainFollower = sigmaNext~_;

// --------------------------------------------------
// Stereo-linked compressor
// --------------------------------------------------

compressor(left, right) = (left*outGain, right*outGain)
    with {
        // Conventional peak detector
        detectorAttackSec = detAttackMs*0.001;
        detectorReleaseSec = detReleaseMs*0.001;

        sidechain = max(abs(left), abs(right));

        detector = sidechain:an.amp_follower_ar(detectorAttackSec,
            detectorReleaseSec);

        // Static compressor curve
        levelDb = 20.0*log10(max(detector, 1.0e-12));

        overDb = levelDb-thresholdDb;

        knee = max(kneeDb, 0.001);
        slope = 1.0-(1.0/max(ratio, 1.0));

        kneePos = max(0.0, overDb+0.5*knee);

        targetGRdB = slope*(pow(min(kneePos, knee), 2.0)/(2.0*knee)+max(kneePos-knee, 0.0));

        // Convert to linear gain reduction
        targetGain = pow(10.0, -targetGRdB/20.0);
        targetGR = 1.0-targetGain;

        // GR envelope timing
        grAttackSec = max(0.0001, grAttackMs*0.001);
        grReleaseSec = max(0.001, grReleaseMs*0.001);

        fa = 1.0/(1.0+grAttackSec*ma.SR/6.28318530718);
        fr = 1.0/(1.0+grReleaseSec*ma.SR/6.28318530718);

        rawSigmaGR = targetGR, fa, fr:sigmaGainFollower;

        // Nonlinear-envelope anti-aliasing filter
        antiAliasHz = max(0.1,
            min(0.499*ma.SR,
                max(1.0/grAttackSec, 1.0/grReleaseSec)));

        smoothedGR = rawSigmaGR:fi.lowpass(2, antiAliasHz);

        outGain = max(0.0, 1.0-smoothedGR)*pow(10.0, makeupDb/20.0);
    };

process = compressor;
