;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.text
  "Text for a terminal, as pure functions of strings: escape sequences
   stripped, untrusted text made printable, display width measured in
   terminal columns, text cut, elided and word-wrapped to a width, and
   rows laid out as an aligned table.

   Text from a forge, a cluster, a mail or any other program can carry
   escape sequences and invisible code points that move the cursor,
   recolour the screen, set the clipboard, open hyperlinks or reorder what
   the reader sees beside them. `printable` removes the sequences and
   writes every hidden code point (see `hidden?`) as a visible \\uXXXX
   escape, so such text is shown as what it is.

   Width follows the terminal convention of wcwidth: a code point in the
   Wide or Fullwidth ranges of Unicode 16.0's East Asian Width property
   takes two columns; a non-spacing or enclosing mark, a format character,
   a control and a Hangul medial or final jamo take none; everything else
   takes one. The JDK offers no East Asian Width property, so those ranges
   are written into this namespace; the categories come from the running
   JVM. Its limits: an ambiguous-width character (such as the ellipsis this
   namespace writes) counts one, as terminals outside CJK locales draw it;
   an emoji sequence joined by U+200D counts the sum of its emoji, which is
   wider than a terminal that draws the sequence as one glyph, and a
   character a terminal draws wide only with U+FE0F (such as U+2764) counts
   one. A measurement errs wide wherever terminals disagree, so text cut to
   a width is at worst a little shorter than it had to be, except for those
   emoji presentation sequences.

   Cutting works on extended grapheme clusters as java.util.regex's \\X
   finds them, so a cut never splits a code point, a base character from its
   combining marks, or an emoji from its modifiers.

   Every refusal is an ex-info whose data carries a stable :type, one of
   `refusal-types`."
  (:require [clojure.string :as str])
  (:import (java.util.regex Pattern)))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-width ::invalid-columns ::invalid-sgr})

(defn- refuse!
  "Throws an ex-info with message whose data is data with :type type."
  [type message data]
  (throw (ex-info message (assoc data :type type))))

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

(defn- check-width!
  "width when it is a non-negative int, else a ::invalid-width refusal
   naming the argument."
  [argument width]
  (when-not (and (int? width) (<= 0 (long width) Integer/MAX_VALUE))
    (refuse! ::invalid-width (str argument " must be an int from 0 to Integer/MAX_VALUE") {:argument argument}))
  (long width))

;; Escape sequences

(def ^:private escape-sequence
  "One escape sequence of ECMA-48, in its 7-bit form (ESC and a byte) or its
   8-bit C1 form:

     - a control string (DCS, SOS, PM, APC), up to its string terminator;
     - an operating system command (OSC, which carries window titles,
       clipboard writes and OSC 8 hyperlinks), up to BEL or the string
       terminator;
     - a control sequence (CSI, which carries colours and cursor motion):
       parameter bytes, intermediate bytes and a final byte;
     - an escape with intermediate bytes (nF) and its final byte;
     - the unfinished start of a control sequence or an escape right
       before another ESC or 8-bit introducer, which a terminal abandons
       for the sequence that follows;
     - a two-byte escape (Fp, Fe, Fs).

   A control string or OSC whose terminator is missing ends before the next
   ESC, or at the end of the text. Removing an abandoned start keeps a
   removal from joining what was left before it with the text after it
   into a new sequence, so stripping once removes everything stripping
   again would."
  (re-pattern
   (str "(?:\\x1B[PX^_]|[\\x{90}\\x{98}\\x{9E}\\x{9F}])[^\\x1B\\x{9C}]*(?:\\x1B\\\\|\\x{9C})?"
        "|(?:\\x1B\\]|\\x{9D})[^\\x07\\x1B\\x{9C}]*(?:\\x07|\\x1B\\\\|\\x{9C})?"
        "|(?:\\x1B\\x5B|\\x{9B})[\\x30-\\x3F]*[\\x20-\\x2F]*[\\x40-\\x7E]"
        "|\\x1B[\\x20-\\x2F]+[\\x30-\\x7E]"
        "|(?:(?:\\x1B\\x5B|\\x{9B})[\\x30-\\x3F]*[\\x20-\\x2F]*|\\x1B[\\x20-\\x2F]*)"
        "(?=[\\x1B\\x{90}\\x{98}\\x{9B}\\x{9D}\\x{9E}\\x{9F}])"
        "|\\x1B[\\x30-\\x7E]")))

(defn strip-escapes
  "s without its escape sequences: colours, cursor motion, OSC strings such
   as hyperlinks and window titles, control strings and two-byte escapes,
   in their 7-bit and 8-bit forms. A control string or OSC whose terminator
   is missing is removed up to the next ESC or the end of s, and the
   unfinished start of a sequence right before another one goes with it. Any other text, a lone ESC
   included, stays, and stripping twice gives what stripping once gives. Takes anything and prints it with str."
  [s]
  (let [s (str s)]
    (if (or (str/index-of s "\u001b") (re-find #"[\x{90}-\x{9F}]" s))
      (str/replace s escape-sequence "")
      s)))

;; Hidden code points

(def ^Pattern hidden-pattern
  "A pattern matching one code point that must not reach a reader raw:
   control characters (C0, DEL, C1), format characters (bidirectional
   controls, zero-width characters, the byte order mark, tags), line and
   paragraph separators, surrogates standing alone, unassigned code points
   and noncharacters, and the default-ignorable code points of no such
   category (the combining grapheme joiner, the Hangul fillers, the Khmer
   inherent vowels, the Mongolian free variation selectors and the
   variation selectors). Each is invisible, reorders text, moves a
   terminal's cursor or cannot be encoded. The pattern is one character
   class, so `(.pattern hidden-pattern)` can be intersected with another.
   Which code points are unassigned depends on the Unicode version of the
   running JVM."
  (re-pattern
   (str "[\\p{Cc}\\p{Cf}\\p{Zl}\\p{Zp}\\p{Cs}\\p{Cn}"
        "\\x{034F}\\x{115F}-\\x{1160}\\x{17B4}-\\x{17B5}\\x{180B}-\\x{180F}"
        "\\x{3164}\\x{FE00}-\\x{FE0F}\\x{FFA0}\\x{E0100}-\\x{E01EF}]")))

(defn hidden?
  "Whether the code point cp is hidden (see `hidden-pattern`)."
  [cp]
  (boolean (re-matches hidden-pattern (String. (Character/toChars (int cp))))))

(defn- visible-escape
  "The code point that starts s written as \\uXXXX, or as \\u{XXXXX} above
   U+FFFF."
  [^String s]
  (let [cp (.codePointAt s 0)]
    (if (> cp 0xFFFF)
      (format "\\u{%X}" cp)
      (format "\\u%04X" cp))))

(def ^:private line-space
  "A run of the characters that break or space a line: tab, line feed,
   vertical tab, form feed, carriage return, space, next line and the line
   and paragraph separators."
  #"[\t\n\x0B\f\r \x{85}\x{2028}\x{2029}]+")

(defn printable
  "s as one line that is safe to print to a terminal: escape sequences
   removed (see `strip-escapes`), every run of tabs, line breaks and spaces
   turned into one space, every other hidden code point (see `hidden?`),
   C1 controls and a lone ESC included, written as a visible \\uXXXX escape
   (\\u{XXXXX} above U+FFFF), and the ends trimmed. Readable text such as
   `Größe` or `東京` stays as it is.

   A hidden code point is shown rather than dropped or turned into a space,
   so `admin\\u200B` cannot pass for `admin` and a bidirectional override
   is seen as one. A backslash in s stays as it is, so a literal `\\u200B`
   in s prints the same as an escaped zero-width space. Applying it twice
   gives the same string as applying it once. Takes anything and prints it
   with str."
  [s]
  (-> (strip-escapes s)
      (str/replace line-space " ")
      (str/replace hidden-pattern visible-escape)
      str/trim))

;; Width

(def ^:private ^"[I" wide-starts
  "The first code points of the ranges whose East Asian Width is Wide or
   Fullwidth in Unicode 16.0, sorted, unassigned code points between two
   ranges merged into one. Planes 2 and 3 count whole."
  (int-array
   [0x1100 0x231A 0x2329 0x23E9 0x23F0 0x23F3 0x25FD 0x2614 0x2630 0x2648
    0x267F 0x268A 0x2693 0x26A1 0x26AA 0x26BD 0x26C4 0x26CE 0x26D4 0x26EA
    0x26F2 0x26F5 0x26FA 0x26FD 0x2705 0x270A 0x2728 0x274C 0x274E 0x2753
    0x2757 0x2795 0x27B0 0x27BF 0x2B1B 0x2B50 0x2B55 0x2E80 0x3041 0x3250
    0xA960 0xAC00 0xF900 0xFE10 0xFE30 0xFF01 0xFFE0 0x16FE0 0x1D300 0x1F004
    0x1F0CF 0x1F18E 0x1F191 0x1F200 0x1F32D 0x1F337 0x1F37E 0x1F3A0 0x1F3CF 0x1F3E0
    0x1F3F4 0x1F3F8 0x1F440 0x1F442 0x1F4FF 0x1F54B 0x1F550 0x1F57A 0x1F595 0x1F5A4
    0x1F5FB 0x1F680 0x1F6CC 0x1F6D0 0x1F6D5 0x1F6EB 0x1F6F4 0x1F7E0 0x1F90C 0x1F93C
    0x1F947 0x1FA70 0x20000]))

(def ^:private ^"[I" wide-ends
  "The last code points of the ranges `wide-starts` begins, in its order."
  (int-array
   [0x115F 0x231B 0x232A 0x23EC 0x23F0 0x23F3 0x25FE 0x2615 0x2637 0x2653
    0x267F 0x268F 0x2693 0x26A1 0x26AB 0x26BE 0x26C5 0x26CE 0x26D4 0x26EA
    0x26F3 0x26F5 0x26FA 0x26FD 0x2705 0x270B 0x2728 0x274C 0x274E 0x2755
    0x2757 0x2797 0x27B0 0x27BF 0x2B1C 0x2B50 0x2B55 0x303E 0x3247 0xA4C6
    0xA97C 0xD7A3 0xFAD9 0xFE19 0xFE6B 0xFF60 0xFFE6 0x1B2FB 0x1D376 0x1F004
    0x1F0CF 0x1F18E 0x1F19A 0x1F320 0x1F335 0x1F37C 0x1F393 0x1F3CA 0x1F3D3 0x1F3F0
    0x1F3F4 0x1F43E 0x1F440 0x1F4FC 0x1F53D 0x1F54E 0x1F567 0x1F57A 0x1F596 0x1F5A4
    0x1F64F 0x1F6C5 0x1F6CC 0x1F6D2 0x1F6DF 0x1F6EC 0x1F6FC 0x1F7F0 0x1F93A 0x1F945
    0x1F9FF 0x1FAF8 0x3FFFD]))

(defn- wide?
  "Whether the code point cp lies in a Wide or Fullwidth range, found by
   binary search over the range starts."
  [cp]
  (let [cp (long cp)]
    (loop [low 0 high (dec (alength wide-starts))]
      (if (> low high)
        ;; high is now the last range starting at or below cp, or -1
        (and (>= high 0) (<= cp (aget wide-ends high)))
        (let [mid (quot (+ low high) 2)]
          (if (<= (aget wide-starts mid) cp)
            (recur (inc mid) high)
            (recur low (dec mid))))))))

(defn code-point-columns
  "The terminal columns the code point cp takes: 0 for a non-spacing or
   enclosing mark, a format character other than the soft hyphen, a control
   and a Hangul medial or final jamo; 2 in a Wide or Fullwidth range; 1
   otherwise."
  [cp]
  (let [cp (int cp)
        category (Character/getType cp)]
    (cond
      (or (and (or (= category Character/NON_SPACING_MARK)
                   (= category Character/ENCLOSING_MARK)
                   (= category Character/FORMAT)
                   (= category Character/CONTROL))
               (not= cp 0xAD))
          (<= 0x1160 cp 0x11FF)
          (<= 0xD7B0 cp 0xD7FF)) 0
      (wide? cp) 2
      :else 1)))

(defn- bare-columns
  "The columns of s, which holds no escape sequence."
  [^String s]
  (let [n (.length s)]
    (loop [i 0 total 0]
      (if (< i n)
        (let [cp (.codePointAt s i)]
          (recur (+ i (Character/charCount cp)) (+ total (long (code-point-columns cp)))))
        total))))

(defn columns
  "The terminal columns s takes when printed, escape sequences excluded
   (see `strip-escapes`), so a coloured text measures as its plain form.
   Each code point counts as `code-point-columns` says. Takes anything and
   prints it with str."
  [s]
  (bare-columns (strip-escapes s)))

;; Cutting

(def ^:private grapheme #"\X")

(defn- clusters
  "The extended grapheme clusters of s, each as [text columns]."
  [s]
  (mapv (fn [c] [c (bare-columns c)]) (re-seq grapheme s)))

(defn- fitting
  "How many of the leading clusters add up to at most budget columns."
  [clusters budget]
  (loop [[[_ w] & more :as left] clusters used 0 n 0]
    (if (and (seq left) (<= (+ used (long w)) budget))
      (recur more (+ used (long w)) (inc n))
      n)))

(defn- texts
  "The texts of clusters, joined."
  [clusters]
  (str/join (map first clusters)))

(defn cut
  "s cut at the end to at most width columns (see `columns`), with an
   ellipsis as the last column where it was cut. A text that fits is
   returned as it is, escape sequences included; one that does not is cut
   from its form without escape sequences, so a cut never splits one. The
   cut falls between grapheme clusters. A width of 0 gives the empty
   string. Refuses a width that is not an int from 0 with ::invalid-width.
   Takes anything and prints it with str."
  [s width]
  (let [width (check-width! "width" width)
        s (str s)]
    (cond
      (<= (columns s) width) s
      (zero? width) ""
      :else (let [parts (clusters (strip-escapes s))]
              (str (texts (take (fitting parts (dec width)) parts)) "…")))))

(defn elide
  "s shortened to at most width columns with an ellipsis in the middle, so
   a long value still shows how it begins and ends. The start keeps half of
   the columns besides the ellipsis, rounded down, and the end the rest. As
   with `cut`, a text that fits is returned as it is, one that does not
   loses its escape sequences, the cuts fall between grapheme clusters, and
   a width of 0 gives the empty string. Refuses a width that is not an int
   from 0 with ::invalid-width. Takes anything and prints it with str."
  [s width]
  (let [width (check-width! "width" width)
        s (str s)]
    (cond
      (<= (columns s) width) s
      (zero? width) ""
      :else (let [parts (clusters (strip-escapes s))
                  budget (dec width)
                  head (take (fitting parts (quot budget 2)) parts)
                  left (- budget (long (reduce + 0 (map second head))))
                  tail (take-last (fitting (rseq parts) left) parts)]
              (str (texts head) "…" (texts tail))))))

;; Wrapping

(defn wrap
  "The lines of s word-wrapped to at most width columns (see `columns`):
   each line of s is a paragraph whose words, separated by whitespace, are
   joined by single spaces into lines as long as fit. A word wider than the
   width stays whole on a line of its own, so a URL or a digest can still
   be copied. An empty line of s stays an empty line. Refuses a width that
   is not an int from 0 with ::invalid-width. Takes anything and prints it
   with str."
  [s width]
  (let [width (check-width! "width" width)]
    (into []
          (mapcat (fn [paragraph]
                    (let [words (remove str/blank? (str/split paragraph #"\s+"))]
                      (if (empty? words)
                        [""]
                        (reduce (fn [lines word]
                                  (let [line (peek lines)]
                                    (if (and line (<= (+ (columns line) 1 (columns word)) width))
                                      (conj (pop lines) (str line " " word))
                                      (conj lines word))))
                                []
                                words)))))
          (str/split-lines (str s)))))

;; Tables

(defn- pad
  "s followed by spaces up to width columns."
  [s width]
  (str s (str/join (repeat (- (long width) (columns s)) \space))))

(defn table
  "The lines of rows laid out as an aligned table, the header line first.
   layout is a sequence of [header accessor] pairs: the accessor, a
   keyword or a function, gives the cell of a row, printed with str. Each
   column is padded to its widest cell in columns (see `columns`), so a
   coloured cell still lines up, columns are separated by two spaces and
   trailing spaces are trimmed. No rows give no lines. Cells are printed as
   they are: make untrusted text `printable` first, because a line break in
   a cell breaks the layout. Refuses a layout that is not a non-empty
   sequence of such pairs with ::invalid-columns."
  [layout rows]
  (when-not (and (sequential? layout)
                 (seq layout)
                 (every? (fn [c] (and (sequential? c) (= 2 (count c)) (ifn? (second c)))) layout))
    (refuse! ::invalid-columns "the layout must be a non-empty sequence of [header accessor] pairs" {}))
  (if (empty? rows)
    []
    (let [grid (into [(mapv (comp str first) layout)]
                     (map (fn [row] (mapv (fn [[_ cell-of]] (str (cell-of row))) layout)))
                     rows)
          widths (apply map (fn [& cells] (apply max (map columns cells))) grid)]
      (mapv (fn [cells] (str/trimr (str/join "  " (map pad cells widths)))) grid))))

;; Data

(defn printable-data
  "data with every string in it, map keys included, made `printable` and
   `cut`, so a structure built from untrusted text can be printed in any
   format without escape sequences, hidden code points or unbounded text.
   width-of maps the map key a string sits under (the nearest key above
   it, nil at the top and for a key itself) to its width in columns.
   Keywords, numbers, instants and other values pass through, and records
   keep their type. A collection nested deeper than max-depth levels is
   replaced by its printed form, with print length and level bounded,
   made printable and cut, so neither deep nor endless data stops the walk.
   Refuses a max-depth that is not an int from 0, and a width width-of
   gives that is not one, with ::invalid-width."
  [data width-of max-depth]
  (let [max-depth (check-width! "max-depth" max-depth)
        fit (fn [k s] (cut (printable s) (check-width! "width-of" (width-of k))))]
    (letfn [(walk [k depth v]
              (cond
                (string? v) (fit k v)
                (not (coll? v)) v
                (> depth max-depth) (fit k (binding [*print-length* 100 *print-level* 4] (pr-str v)))
                (map? v) (let [entry (fn [[mk mv]]
                                       [(if (string? mk) (fit nil mk) mk)
                                        (walk mk (inc depth) mv)])]
                           (if (record? v)
                             (reduce (fn [m [old :as e]]
                                       (let [[mk mv] (entry e)]
                                         (assoc (if (= old mk) m (dissoc m old)) mk mv)))
                                     v v)
                             (into (empty v) (map entry) v)))
                (vector? v) (mapv #(walk k (inc depth) %) v)
                (set? v) (into (empty v) (map #(walk k (inc depth) %)) v)
                :else (doall (map #(walk k (inc depth) %) v))))]
      (walk nil 0 data))))

;; Colour

(defn paint
  "text wrapped in the SGR escape sequence sgr and a reset, such as
   (paint \"failed\" \"1;31\") for bold red. Whether to colour at all is the
   caller's decision. Refuses an sgr that is not one to sixteen numbers of
   at most three digits separated by semicolons with ::invalid-sgr, so no
   other sequence can be written through it. Takes any text and prints it
   with str."
  [text sgr]
  (when-not (and (string? sgr) (re-matches #"\d{1,3}(?:;\d{1,3}){0,15}" sgr))
    (refuse! ::invalid-sgr "sgr must be numbers separated by semicolons, such as \"1;31\"" {}))
  (str "\u001b[" sgr "m" text "\u001b[0m"))
