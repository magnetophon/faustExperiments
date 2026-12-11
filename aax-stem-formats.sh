#!/usr/bin/env bash
# AAX stem formats (in AAX channel order) as an aligned CSV, using VST3 names.
# Usage: aax-stem-formats.sh [output.csv]
set -euo pipefail

out=${1:-aax-stem-formats.csv}
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT

# fetch_file URL REV PATH DEST: shallow, blobless fetch of a single file
fetch_file() {
    local dir
    dir=$(mktemp -d -p "$tmp")
    git init -q "$dir"
    git -C "$dir" remote add origin "$1"
    git -C "$dir" fetch -q --depth 1 --filter=blob:none origin "$2"
    git -C "$dir" show "$2:$3" | tr -d '\r' >"$4"
}

fetch_file https://github.com/juce-framework/JUCE \
    ae9ad0d7bc5f7a96d11c69b23c1560132aadb99a \
    modules/juce_audio_plugin_client/AAX/SDK/Interfaces/AAX_Enums.h \
    "$tmp/aax.h"
fetch_file https://github.com/steinbergmedia/vst3_pluginterfaces \
    4f547e8e102b47de4a8b8aaf343c73b700786372 \
    vst/vstspeaker.h \
    "$tmp/vst.h"

awk '
function die(msg) { print "error: " msg > "/dev/stderr"; failed = 1; exit 1 }

# order-independent key for a space separated speaker list
function key(list,    a, n, i, j, t, k) {
    n = split(list, a, " ")
    for (i = 2; i <= n; i++)
        for (j = i; j > 1 && a[j-1] > a[j]; j--) { t = a[j]; a[j] = a[j-1]; a[j-1] = t }
    for (i = 1; i <= n; i++) k = k a[i] " "
    return k
}

BEGIN {
    # AAX speaker name -> VST3 speaker name (identical ones are omitted).
    # In VST3 7.x layouts, Sl/Sr are the sides and Ls/Rs the rears.
    split("Lss Sl Rss Sr Lsr Ls Rsr Rs Ltf Tfl Rtf Tfr Lts Tsl Rts Tsr " \
          "Ltm Tsl Rtm Tsr Ltr Trl Rtr Trr", m, " ")
    for (i = 1; i in m; i += 2) vst[m[i]] = m[i+1]

    # CSV speaker columns; keeps the AAX channel order in every row
    ncols = split("L Lc C Rc R Lw Rw Sl Sr Ls Cs Rs LFE Tfl Tfr Tsl Tsr Trl Trr", cols, " ")
    for (i = 1; i <= ncols; i++) colof[cols[i]] = i
    colof["S"] = colof["Cs"]
    colof["M"] = colof["C"]
}

# first file: VST3 kString* definitions
FNR == NR {
    if ($0 ~ /^const CString kString/) {
        split($0, q, "\"")
        str[$3] = q[2]
        order[++nstr] = $3
    }
    next
}

# second file: AAX enum entries that have a channel comment
/AAX_eStemFormat_.*= *AAX_STEM_FORMAT *\(.*\/\/\/</ {
    if (!joined) {
        # kStringFoo holds the format name, kStringFooS its speakers
        for (i = 1; i <= nstr; i++) {
            id = order[i]
            if ((id "S") in str && !(key(str[id "S"]) in fmt))
                fmt[key(str[id "S"])] = str[id]
            if (id ~ /^kStringAmbi[0-9].*Order$/)
                ambi[substr(id, 12, 1)] = id
        }
        joined = 1
    }

    aax = $1
    split($0, p, /[(),]/)
    count = p[3] + 0
    desc = $0
    sub(/.*\/\/\/< */, "", desc)

    row++
    nch[row] = count

    if (aax ~ /Ambi_[0-9]_ACN/) {
        match(aax, /Ambi_[0-9]/)
        o = substr(aax, RSTART + 5, 1)
        if (!(o in ambi)) die("no VST3 name for " aax)
        name[row] = str[ambi[o]]
        acn[row] = str[ambi[o] "S"]
        next
    }

    n = split(desc, ch, " ")
    if (n != count) die(aax ": expected " count " channels, got " n)
    list = ""
    prev = 0
    for (i = 1; i <= n; i++) {
        s = (ch[i] in vst) ? vst[ch[i]] : ch[i]
        if (!(s in colof)) die(aax ": unknown speaker " s)
        if (colof[s] <= prev) die(aax ": columns would reorder " desc)
        prev = colof[s]
        cell[row, prev] = s
        list = list s " "
    }
    if (!(key(list) in fmt)) die(aax ": no VST3 format with speakers " list)
    name[row] = fmt[key(list)]
}

END {
    if (failed) exit 1
    if (!row) die("no AAX stem formats found")

    # build the table, then pad each column to its widest entry
    t[0, 1] = "Format"
    t[0, 2] = "Ch"
    for (c = 1; c <= ncols; c++) t[0, c+2] = cols[c]
    last = ncols + 3
    t[0, last] = "ACN"
    for (r = 1; r <= row; r++) {
        t[r, 1] = name[r]
        t[r, 2] = nch[r]
        for (c = 1; c <= ncols; c++) t[r, c+2] = cell[r, c]
        t[r, last] = acn[r]
    }
    for (r = 0; r <= row; r++)
        for (c = 1; c <= last; c++)
            if (length(t[r, c]) > w[c]) w[c] = length(t[r, c])
    for (r = 0; r <= row; r++) {
        line = ""
        for (c = 1; c < last; c++)
            line = line sprintf("%-*s, ", w[c], t[r, c])
        line = line t[r, last]
        sub(/ +$/, "", line)
        print line
    }
}
' "$tmp/vst.h" "$tmp/aax.h" >"$tmp/out.csv"

mv "$tmp/out.csv" "$out"
echo "wrote $out" >&2
