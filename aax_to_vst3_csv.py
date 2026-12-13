#!/usr/bin/env python3
"""
Convert JUCE/AAX stem format definitions into a human-readable CSV
using Steinberg VST3 speaker-bit channel ordering.

Sources are pinned to specific commits.
No third-party Python dependencies required.
"""

import argparse
import csv
import re
import subprocess
from pathlib import Path

JUCE_URL = "https://github.com/juce-framework/JUCE.git"
VST3_URL = "https://github.com/steinbergmedia/vst3_pluginterfaces.git"

JUCE_COMMIT = "ae9ad0d7bc5f7a96d11c69b23c1560132aadb99a"
VST3_COMMIT = "4f547e8e102b47de4a8b8aaf343c73b700786372"

JUCE_HEADER = (
    "modules/juce_audio_plugin_client/AAX/SDK/Interfaces/AAX_Enums.h"
)
VST3_HEADER = "vst/vstspeaker.h"

# AAX speaker labels -> equivalent VST3 speaker labels.
AAX_TO_VST3 = {
    "M": "M",
    "L": "L",
    "R": "R",
    "C": "C",
    "LFE": "LFE",
    "Ls": "Ls",
    "Rs": "Rs",
    "S": "Cs",
    "Cs": "Cs",
    "Lc": "Lc",
    "Rc": "Rc",

    # AAX extended surround labels
    "Lss": "Ls",
    "Rss": "Rs",
    "Lsr": "Sl",
    "Rsr": "Sr",

    # AAX height labels
    "Ltf": "Tfl",
    "Rtf": "Tfr",
    "Ltr": "Trl",
    "Rtr": "Trr",
    "Lts": "Tsl",
    "Rts": "Tsr",
    "Ltm": "Tsl",
    "Rtm": "Tsr",

    # Wide channels
    "Lw": "Lw",
    "Rw": "Rw",
}


def run(*args):
    subprocess.run(args, check=True)


def clone_at_commit(url, commit, destination):
    """Clone a repository at an exact commit."""
    destination = Path(destination)

    if not destination.exists():
        run("git", "init", str(destination))
        run("git", "-C", str(destination),
            "remote", "add", "origin", url)

    run("git", "-C", str(destination),
        "fetch", "--depth", "1", "origin", commit)

    run("git", "-C", str(destination),
        "checkout", "--detach", "FETCH_HEAD")


def read_file(root, filename):
    return (Path(root) / filename).read_text(encoding="utf-8")


def parse_vst3_speakers(header):
    """
    Extract VST3 speaker names and bit positions.

    The ordering matches Steinberg's getSpeaker():
    ascending speaker bit position.
    """
    speakers = {}

    pattern = re.compile(
        r"const\s+Speaker\s+(kSpeaker\w+)\s*=\s*"
        r"(?:\(Speaker\)\s*)?1\s*<<\s*(\d+)"
    )

    for name, bit in pattern.findall(header):
        label = name.removeprefix("kSpeaker")
        label = name.removeprefix("kSpeaker")
        if label == "Lfe":
            label = "LFE"
        speakers[label] = int(bit)

    # Mono and surround aliases.
    speakers["Cs"] = speakers["S"]

    return speakers


def parse_aax_formats(header):
    """Extract AAX_EStemFormat definitions and channel comments."""
    formats = []

    in_enum = False

    pattern = re.compile(
        r"AAX_eStemFormat_(\w+)\s*=\s*"
        r"AAX_STEM_FORMAT\s*\(\s*(\d+)\s*,\s*(\d+)\s*\)"
        r"\s*,?\s*///<\s*(.*)"
    )

    for line in header.splitlines():
        if "enum AAX_EStemFormat" in line:
            in_enum = True
            continue

        if in_enum and "};" in line:
            break

        if not in_enum:
            continue

        match = pattern.search(line)
        if not match:
            continue

        name, index, count, comment = match.groups()

        # Keep speaker labels, excluding descriptive prose.
        labels = comment.split()

        formats.append({
            "name": name,
            "index": int(index),
            "count": int(count),
            "labels": labels,
        })

    return formats


def get_ordered_channels(aax_format, vst_speakers):
    """
    Translate AAX labels and reorder them by VST3 speaker bit position.

    Ambisonics use ACN channel ordering instead of speaker ordering.
    """
    name = aax_format["name"]
    count = aax_format["count"]
    labels = aax_format["labels"]

    if name.startswith("Ambi_"):
        return None, []
        # return [f"ACN{i}" for i in range(count)], []

    translated = []
    unknown = []

    for label in labels:
        if label in AAX_TO_VST3:
            vst_label = AAX_TO_VST3[label]

            if vst_label not in vst_speakers:
                unknown.append(label)
            else:
                translated.append(vst_label)
        else:
            unknown.append(label)

    # Remove accidental duplicate speaker entries.
    translated = list(dict.fromkeys(translated))

    # VST3 getSpeaker() ordering: ascending bit position.
    translated.sort(key=lambda speaker: vst_speakers[speaker])

    # A mismatch indicates an incomplete mapping or an unusual format.
    if len(translated) != count:
        unknown.append(
            f"CHANNEL_COUNT_MISMATCH: expected {count}, "
            f"mapped {len(translated)}"
        )

    return translated, unknown


def old_export_csv(formats, vst_speakers, output):
    max_channels = max(f["count"] for f in formats)

    columns = [
        "AAX_Format",
        "AAX_Index",
        "Channel_Count",
        "Channels_VST3_Order",
    ]

    columns += [
        f"Channel_{i:02d}"
        for i in range(1, max_channels + 1)
    ]

    columns += ["Unmapped_Labels"]

    with open(output, "w", newline="", encoding="utf-8-sig") as file:
        writer = csv.DictWriter(file, fieldnames=columns)
        writer.writeheader()

        for fmt in formats:
            channels, unknown = get_ordered_channels(
                fmt, vst_speakers
            )

            row = {
                "AAX_Format": fmt["name"],
                "AAX_Index": fmt["index"],
                "Channel_Count": fmt["count"],
                "Channels_VST3_Order": " ".join(channels),
                "Unmapped_Labels": "; ".join(unknown),
            }

            for i, channel in enumerate(channels, start=1):
                row[f"Channel_{i:02d}"] = channel

            writer.writerow(row)


def export_csv(formats, vst_speakers, output):

    speaker_columns = [
        "L", "Lc", "C", "Rc", "R",
        "Lw", "Rw",
        "Sl", "Sr",
        "Ls", "Cs", "Rs",
        "LFE",
        "Tfl", "Tfr",
        "Tsl", "Tsr",
        "Trl", "Trr",
    ]

    # Human-readable AAX format names
    format_names = {
        "Mono": "Mono",
        "Stereo": "Stereo",
        "LCR": "LRC",
        "LCRS": "LRCS",
        "Quad": "Quadro",
        "5_0": "5.0",
        "5_1": "5.1",
        "6_0_Cine": "6.0 Cine",
        "6_1_Cine": "6.1 Cine",
        "7_0_SDDS": "7.0 SDDS",
        "7_1_SDDS": "7.1 SDDS",
        "7_0": "7.0",
        "7_1": "7.1",
        "7_0_2": "7.0.2",
        "7_1_2": "7.1.2",
        "5_0_2": "5.0.2 Top Side",
        "5_1_2": "5.1.2 Top Side",
        "5_0_4": "5.0.4",
        "5_1_4": "5.1.4",
        "7_0_4": "7.0.4",
        "7_1_4": "7.1.4",
        "7_0_6": "7.0.6",
        "7_1_6": "7.1.6",
        "9_0_4": "9.0.4",
        "9_1_4": "9.1.4",
        "9_0_6": "9.0.6",
        "9_1_6": "9.1.6",
    }

    # Fixed-width columns for visual alignment
    format_width = max(
        12,
        max(len(format_names.get(f["name"], f["name"]))
            for f in formats if not f["name"].startswith("Ambi_"))
    )

    channel_width = 3
    speaker_width = 4

    def make_row(values):
        return (
            f"{values[0]:<{format_width}} , "
            f"{values[1]:>{channel_width}} , "
            + " , ".join(
                f"{value:>{speaker_width}}"
                for value in values[2:]
            )
            + " ,"
        )

    header = ["Format", "Ch"] + speaker_columns

    lines = [
        make_row(header)
    ]

    # Sort formats by original AAX index
    for fmt in sorted(formats, key=lambda f: f["index"]):

        # Skip Ambisonics
        if fmt["name"].startswith("Ambi_"):
            continue

        channels, unknown = get_ordered_channels(
            fmt, vst_speakers
        )

        if channels is None:
            continue

        # Create an empty speaker-position map
        positions = {speaker: "" for speaker in speaker_columns}

        for channel in channels:
            if channel in positions:
                positions[channel] = channel

        # Human-readable format name
        display_name = format_names.get(
            fmt["name"],
            fmt["name"].replace("_", ".")
        )

        values = [
            display_name,
            str(fmt["count"]),
        ] + [
            positions[speaker]
            for speaker in speaker_columns
        ]

        lines.append(make_row(values))

    # Write aligned output
    with open(output, "w", encoding="utf-8-sig", newline="") as file:
        file.write("\n".join(lines))
        file.write("\n")

    print(f"Created {output}")

def export_csv(formats, vst_speakers, output):
    max_channels = max(f["count"] for f in formats)

    columns = [
        "AAX_Format",
        "AAX_Index",
        "Channel_Count",
        "Channels_VST3_Order",
    ]

    columns += [
        f"Channel_{i:02d}"
        for i in range(1, max_channels + 1)
    ]

    columns += ["Unmapped_Labels"]

    with open(output, "w", newline="", encoding="utf-8-sig") as file:
        writer = csv.DictWriter(file, fieldnames=columns)
        writer.writeheader()

        for fmt in formats:
            channels, unknown = get_ordered_channels(
                fmt, vst_speakers
            )

            # Skip Ambisonics
            if channels is None:
                continue

            row = {
                "AAX_Format": fmt["name"],
                "AAX_Index": fmt["index"],
                "Channel_Count": fmt["count"],
                "Channels_VST3_Order": ", ".join(channels),
                "Unmapped_Labels": "; ".join(unknown),
            }

            for i, channel in enumerate(channels, start=1):
                row[f"Channel_{i:02d}"] = channel

            writer.writerow(row)

def main():
    parser = argparse.ArgumentParser(
        description="Convert AAX stem formats to VST3-ordered CSV."
    )

    parser.add_argument(
        "--workdir",
        default="audio_sdk_sources",
        help="Directory used for cloned repositories.",
    )

    parser.add_argument(
        "--output",
        default="aax_stem_formats.csv",
        help="Output CSV filename.",
    )

    args = parser.parse_args()

    workdir = Path(args.workdir)
    workdir.mkdir(parents=True, exist_ok=True)

    juce_dir = workdir / "JUCE"
    vst3_dir = workdir / "vst3_pluginterfaces"

    print("Cloning JUCE...")
    clone_at_commit(JUCE_URL, JUCE_COMMIT, juce_dir)

    print("Cloning VST3 pluginterfaces...")
    clone_at_commit(VST3_URL, VST3_COMMIT, vst3_dir)

    print("Reading source headers...")

    aax_header = read_file(juce_dir, JUCE_HEADER)
    vst_header = read_file(vst3_dir, VST3_HEADER)

    print("Parsing VST3 speaker definitions...")
    vst_speakers = parse_vst3_speakers(vst_header)

    print("Parsing AAX stem formats...")
    formats = parse_aax_formats(aax_header)

    if not formats:
        raise RuntimeError("No AAX stem formats were found.")

    print(f"Found {len(formats)} AAX stem formats.")

    print("Generating CSV...")
    export_csv(formats, vst_speakers, args.output)

    print(f"Done: {args.output}")


if __name__ == "__main__":
    main()
