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
  (:import (java.util Locale)
           (java.util.regex Pattern)))

(set! *warn-on-reflection* true)

(def refusal-types
  "Every :type a refusal carries."
  #{::invalid-width ::invalid-columns ::invalid-sgr ::invalid-options ::invalid-number ::too-long ::too-deep})

(defn- refuse!
  "Throws an ex-info with message whose data is data with :type type."
  [type message data]
  (throw (ex-info message (assoc data :type type))))

(defn refusal?
  "Whether e is a refusal of this namespace."
  [e]
  (contains? refusal-types (:type (ex-data e))))

(defn- check-width!
  "width when it is an int from 0 to most (Integer/MAX_VALUE when not
   given), else a ::invalid-width refusal naming the argument."
  ([argument width] (check-width! argument width Integer/MAX_VALUE))
  ([argument width most]
   (when-not (and (int? width) (<= 0 (long width) (long most)))
     (refuse! ::invalid-width (str argument " must be an int from 0 to "
                                   (if (= Integer/MAX_VALUE most) "Integer/MAX_VALUE" most))
              {:argument argument}))
   (long width)))

(def max-data-depth
  "The deepest nesting of collections this namespace walks or prints: the
   largest max-depth `printable-data` takes, and the *print-level* at
   which a value given where text is expected is printed. Each of those
   walks recurses, and at this depth it stays well within a default
   thread stack, on the JVM and under babashka."
  256)

(defn- text-of
  "x when it is a string, else x printed with str under a *print-level*
   of `max-data-depth`, so on the JVM deeper collections print as #.
   Refuses with ::too-deep a value whose printing still runs out of
   stack: nested Java collections, which print themselves without
   *print-level*, and under babashka, whose str ignores it, any value
   nested that deep."
  ^String [x]
  (if (string? x)
    x
    (try (binding [*print-level* max-data-depth] (str x))
         (catch StackOverflowError _
           (refuse! ::too-deep "the value nests too deep to print" {})))))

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
   included, stays, and stripping twice gives what stripping once gives. Takes anything and prints it with str
   under a *print-level* of `max-data-depth`, and refuses with ::too-deep a value that nests too deep to print."
  [s]
  (let [s (text-of s)]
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
   with str as `strip-escapes` does."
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
   be copied. An empty line of s stays an empty line, also at its end; a
   final line break ends the last line without starting another. Refuses a width that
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
          (let [s (str s)
                lines (str/split s #"\r?\n" -1)]
            (if (str/ends-with? s "\n") (pop lines) lines)))))

;; Tables

(def max-pad-width
  "The widest a `pad` may make a text, in columns. The padding is built
   as a string, so a width near Integer/MAX_VALUE would need more memory
   than any heap holds."
  1048576)

(defn pad
  "s followed by spaces up to width columns (see `columns`), so a coloured
   or wide text still fills exactly width columns; a text already as wide
   or wider is returned as it is. Refuses a width that is not an int from
   0 to `max-pad-width` with ::invalid-width. Takes anything and prints it
   with str."
  [s width]
  (let [width (check-width! "width" width)
        _ (when (< (long max-pad-width) width)
            (refuse! ::invalid-width (str "width must be an int from 0 to " max-pad-width) {:argument "width"}))
        s (str s)]
    (str s (str/join (repeat (- width (columns s)) \space)))))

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

(def max-sequence-items
  "The most items `printable-data` walks in a sequence that is not
   counted before it prints the sequence bounded instead."
  10000)

(defn printable-data
  "data with every string in it, map keys included, made `printable` and
   `cut`, so a structure built from untrusted text can be printed in any
   format without escape sequences, hidden code points or unbounded text.
   width-of, a function or a map, maps the map key a string sits under
   (the nearest key above it, nil at the top and for a key itself) to its
   width in columns.
   Keywords, numbers, instants and other values pass through, and records
   keep their type. A collection nested deeper than max-depth levels,
   and a sequence that is not counted (a lazy one) and holds more than
   `max-sequence-items` items, are replaced by their printed form, with
   print length and level bounded, made printable and cut, so neither
   deep nor endless data stops the walk.
   Refuses a max-depth that is not an int from 0 to `max-data-depth`, a
   width-of that is neither a function nor a map, and a width width-of
   gives that is not an int from 0, with ::invalid-width."
  [data width-of max-depth]
  (when-not (or (fn? width-of) (map? width-of))
    (refuse! ::invalid-width "width-of must be a function or a map" {:argument "width-of"}))
  (let [max-depth (check-width! "max-depth" max-depth max-data-depth)
        fit (fn [k s] (cut (printable s) (check-width! "width-of" (width-of k))))]
    (letfn [(walk [k depth v]
              (cond
                (string? v) (fit k v)
                (not (coll? v)) v
                (or (> depth max-depth)
                    (and (seq? v) (not (counted? v))
                         (< (long max-sequence-items) (bounded-count (inc (long max-sequence-items)) v))))
                (fit k (binding [*print-length* 100 *print-level* 4] (pr-str v)))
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
   with str as `strip-escapes` does, refusing a value that nests too deep
   to print with ::too-deep."
  [text sgr]
  (when-not (and (string? sgr) (re-matches #"\d{1,3}(?:;\d{1,3}){0,15}" sgr))
    (refuse! ::invalid-sgr "sgr must be numbers separated by semicolons, such as \"1;31\"" {}))
  (str "\u001b[" sgr "m" (text-of text) "\u001b[0m"))

;; Excerpts

(def ^:private excerpt-starts
  "Where an excerpt is taken from."
  #{:head :tail :first-line :last-line})

(def ^:private line-break
  "One line break: CR LF, LF, CR, next line, or a line or paragraph
   separator."
  #"\r\n|[\n\r\x{85}\x{2028}\x{2029}]")

(defn- excerpt-options
  "opts merged over {:from :head :max-columns 200}, refusing what is not a
   map, an unknown key, a :from outside `excerpt-starts` and a :max-columns
   that is not an int from 0 with ::invalid-options."
  [opts]
  (when-not (or (nil? opts) (map? opts))
    (refuse! ::invalid-options "the options must be a map" {}))
  (when-let [unknown (seq (remove #{:from :max-columns} (keys opts)))]
    (refuse! ::invalid-options (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
  (let [{:keys [from max-columns] :as opts} (merge {:from :head :max-columns 200} opts)]
    (when-not (contains? excerpt-starts from)
      (refuse! ::invalid-options ":from must be one of :head, :tail, :first-line or :last-line" {:option :from}))
    (when-not (and (int? max-columns) (<= 0 (long max-columns) Integer/MAX_VALUE))
      (refuse! ::invalid-options ":max-columns must be an int from 0 to Integer/MAX_VALUE" {:option :max-columns}))
    opts))

(defn- window
  "At most n characters of s from its start (at-end? false) or its end,
   moved by one where the edge would split a surrogate pair. The bound
   keeps the work an excerpt does independent of the length of s."
  ^String [^String s n at-end?]
  (let [len (.length s)
        n (long n)]
    (cond
      (<= len n) s
      at-end? (let [from (- len n)]
                (subs s (if (Character/isLowSurrogate (.charAt s from)) (inc from) from)))
      :else (subs s 0 (if (Character/isHighSurrogate (.charAt s (dec n))) (dec n) n)))))

(defn- fit-head
  "s, printable, cut at its end to width columns with … as the last
   column, also when it fits but cut? says text after it was left out."
  [s width cut?]
  (let [width (long width)]
    (cond
      (and (not cut?) (<= (bare-columns s) width)) s
      (zero? width) ""
      :else (let [parts (clusters s)]
              (str (str/trimr (texts (take (fitting parts (dec width)) parts))) "…")))))

(defn- fit-tail
  "s, printable, cut at its start to width columns with … as the first
   column, also when it fits but cut? says text before it was left out."
  [s width cut?]
  (let [width (long width)]
    (cond
      (and (not cut?) (<= (bare-columns s) width)) s
      (zero? width) ""
      :else (let [parts (clusters s)]
              (str "…" (str/triml (texts (take-last (fitting (rseq parts) (dec width)) parts))))))))

(defn excerpt
  "A short piece of untrusted text s, such as a program's stderr, a
   server's answer or a banner, as one line that is safe to put into a
   message: made `printable` (escape sequences removed, line breaks and
   runs of spaces turned into one space, hidden code points shown as
   \\uXXXX) and cut to at most :max-columns terminal columns (see
   `columns`), with … marking every cut.

   :from chooses the piece: :head (the default) keeps the start of s,
   :tail its end, where a program usually says what went wrong,
   :first-line and :last-line the first or last line that is not blank,
   cut at its end. :max-columns defaults to 200.

   The cuts fall between grapheme clusters, so a cut never splits a code
   point, a surrogate pair or a character from its combining marks. Only
   a window of 1024 + 8 * :max-columns characters at the chosen end of s
   is read, so the work is bounded whatever the length of s, and text left
   outside the window counts as cut. Refuses options that are not a map
   of those keys with ::invalid-options. Takes anything and prints it with
   str."
  ([s] (excerpt s nil))
  ([s opts]
   (let [{:keys [from max-columns]} (excerpt-options opts)
         s (str s)
         at-end? (contains? #{:tail :last-line} from)
         w (window s (+ 1024 (* 8 (long max-columns))) at-end?)
         windowed? (< (.length w) (.length s))]
     (case from
       :head (fit-head (printable w) max-columns windowed?)
       :tail (fit-tail (printable w) max-columns windowed?)
       (let [lines (remove str/blank? (map printable (str/split w line-break)))
             line (if (= :first-line from) (first lines) (last lines))]
         (fit-head (or line "") max-columns false))))))

;; Quantities for people

(def ^:private duration-units
  "The units of `duration-text`, largest first, with their milliseconds."
  [["d" 86400000] ["h" 3600000] ["m" 60000] ["s" 1000] ["ms" 1]])

(defn duration-text
  "The duration of ms milliseconds for a person, largest units first:
   `3d 4h`, `5m`, `1m 30s`, `250ms`, `0ms`. At most :units units are
   shown (2 by default, 1 to 5), counted from the largest that is not
   zero; a unit that is zero after it is left out, and what is too small
   to show is dropped, never rounded up, so the text never says more time
   passed than did. Refuses an ms that is not a non-negative int with
   ::invalid-number and options that are not a map holding only :units
   from 1 to 5 with ::invalid-options."
  ([ms] (duration-text ms nil))
  ([ms opts]
   (when-not (or (nil? opts) (map? opts))
     (refuse! ::invalid-options "the options must be a map" {}))
   (when-let [unknown (seq (remove #{:units} (keys opts)))]
     (refuse! ::invalid-options (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
   (let [units (get opts :units 2)]
     (when-not (and (int? units) (<= 1 (long units) 5))
       (refuse! ::invalid-options ":units must be an int from 1 to 5" {:option :units}))
     (when-not (and (int? ms) (not (neg? (long ms))))
       (refuse! ::invalid-number "a duration must be a non-negative int of milliseconds" {}))
     (let [parts (loop [left (long ms) [[unit size] & more] duration-units parts []]
                   (if unit
                     (let [n (quot left (long size))]
                       (recur (rem left (long size)) more (conj parts [n unit])))
                     parts))
           shown (->> parts
                      (drop-while (comp zero? first))
                      (take units)
                      (remove (comp zero? first)))]
       (if (seq shown)
         (str/join " " (map (fn [[n unit]] (str n unit)) shown))
         "0ms")))))

(def ^:private byte-units
  "The unit names of `bytes-text` above bytes, per base."
  {1024 ["KiB" "MiB" "GiB" "TiB" "PiB" "EiB"]
   1000 ["kB" "MB" "GB" "TB" "PB" "EB"]})

(defn bytes-text
  "The size of n bytes for a person: `512 B` below one :base, else in the
   largest unit that keeps the number at least 1, with one decimal below
   10 and none from 10, rounded half up: `1.5 KiB`, `12 MiB`. :base 1024
   (the default) writes the IEC units KiB, MiB, GiB, TiB, PiB and EiB;
   :base 1000 the SI units kB, MB, GB, TB, PB and EB. A number that rounds
   up to a whole :base moves to the next unit, so `1024 KiB` is written
   `1.0 MiB`. Digits are written the same way in every locale. Refuses an
   n that is not a non-negative int with ::invalid-number and options
   that are not a map holding only :base 1024 or 1000 with
   ::invalid-options."
  ([n] (bytes-text n nil))
  ([n opts]
   (when-not (or (nil? opts) (map? opts))
     (refuse! ::invalid-options "the options must be a map" {}))
   (when-let [unknown (seq (remove #{:base} (keys opts)))]
     (refuse! ::invalid-options (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
   (let [base (get opts :base 1024)]
     (when-not (contains? byte-units base)
       (refuse! ::invalid-options ":base must be 1024 or 1000" {:option :base}))
     (when-not (and (int? n) (not (neg? (long n))))
       (refuse! ::invalid-number "a size must be a non-negative int of bytes" {}))
     (if (< (long n) (long base))
       (str n " B")
       (loop [value (/ (double n) (double base)) [unit & more] (byte-units base)]
         (let [^String pattern (if (< value 9.95) "%.1f" "%.0f")
               text (String/format Locale/ROOT pattern (object-array [value]))]
           (if (and (seq more) (>= (Double/parseDouble text) (double base)))
             (recur (/ value (double base)) more)
             (str text " " unit))))))))

;; Similarity

(def max-similarity-code-points
  "The most code points `edit-distance` compares in one string."
  4096)

(defn- code-points
  "The code points of s as an int array, refusing more than
   `max-similarity-code-points` with ::too-long."
  ^ints [^String s]
  (when (> (.codePointCount s 0 (.length s)) (long max-similarity-code-points))
    (refuse! ::too-long (str "a string to compare holds more than " max-similarity-code-points " code points") {:limit max-similarity-code-points}))
  (.toArray (.codePoints s)))

(defn- next-row
  "Fills current, the row of the distance table after previous, for the
   code point x of the first string against ys, and returns the row's
   smallest value."
  ^long [^ints previous ^ints current x ^ints ys]
  (let [m (alength ys)
        x (int x)]
    (loop [j 0
           row-min (long (aget current 0))]
      (if (< j m)
        (let [cost (if (= x (aget ys j)) 0 1)
              v (min (inc (aget current j))
                     (inc (aget previous (inc j)))
                     (+ (aget previous j) cost))]
          (aset current (inc j) (int v))
          (recur (inc j) (min row-min v)))
        row-min))))

(defn edit-distance
  "The Levenshtein distance between the strings a and b, counted in code
   points: how many insertions, deletions and substitutions of one code
   point turn a into b. With bound, nil as soon as the distance is known
   to exceed bound, so the work stops at the first row of the table that
   cannot lead back within it. Refuses a string longer than
   `max-similarity-code-points` with ::too-long, and anything but two
   strings and a bound that is nil or a non-negative int with
   ::invalid-options."
  ([a b] (edit-distance a b nil))
  ([a b bound]
   (when-not (and (string? a) (string? b))
     (refuse! ::invalid-options "edit-distance compares two strings" {}))
   (when-not (or (nil? bound) (and (int? bound) (<= 0 (long bound) Integer/MAX_VALUE)))
     (refuse! ::invalid-options "the bound must be nil or an int from 0 to Integer/MAX_VALUE" {:option :bound}))
   (let [xs (code-points a)
         ys (code-points b)
         n (alength xs)
         m (alength ys)
         limit (if bound (long bound) Long/MAX_VALUE)]
     (when (<= (abs (- n m)) limit)
       (loop [i 0
              ^ints previous (int-array (range (inc m)))]
         (if (= i n)
           (let [d (long (aget previous m))]
             (when (<= d limit) d))
           (let [current (int-array (inc m))]
             (aset current 0 (int (inc i)))
             (when (<= (next-row previous current (aget xs i) ys) limit)
               (recur (inc i) current)))))))))

(defn closest
  "The candidates, strings, nearest to target by `edit-distance`, nearest
   first and in their given order among equals: the names to offer after
   an unknown command, option or book. A candidate is near when it lies
   within :max-distance edits (by default a third of target's code
   points, at least 1), and at most :limit (3 by default) are returned.
   A candidate whose length alone puts it out of reach costs nothing;
   target and every candidate within reach by length are bounded by
   `max-similarity-code-points`, and an over-long candidate is refused
   with ::too-long naming its :index. Refuses options that are not a map of those keys with non-negative int values
   with ::invalid-options."
  ([target candidates] (closest target candidates nil))
  ([target candidates opts]
   (when-not (or (nil? opts) (map? opts))
     (refuse! ::invalid-options "the options must be a map" {}))
   (when-let [unknown (seq (remove #{:max-distance :limit} (keys opts)))]
     (refuse! ::invalid-options (str "unknown options " (pr-str (vec unknown))) {:unknown (vec unknown)}))
   (when-not (string? target)
     (refuse! ::invalid-options "the target must be a string" {}))
   (let [n (alength (code-points target))
         {:keys [max-distance limit]} (merge {:max-distance (max 1 (quot n 3)) :limit 3} opts)]
     (doseq [[k v] {:max-distance max-distance :limit limit}]
       (when-not (and (int? v) (<= 0 (long v) Integer/MAX_VALUE))
         (refuse! ::invalid-options (str k " must be an int from 0 to Integer/MAX_VALUE") {:option k})))
     (->> candidates
          (keep-indexed (fn [i c]
                          (when-not (string? c)
                            (refuse! ::invalid-options "every candidate must be a string" {}))
                          (when (<= (abs (- n (.codePointCount ^String c 0 (.length ^String c)))) (long max-distance))
                            (when (> (.codePointCount ^String c 0 (.length ^String c)) (long max-similarity-code-points))
                              (refuse! ::too-long (str "candidate " i " holds more than " max-similarity-code-points " code points") {:limit max-similarity-code-points :index i}))
                            (when-let [d (edit-distance target c max-distance)]
                              [d i c]))))
          (sort-by (fn [[d i]] [d i]))
          (take limit)
          (mapv peek)))))

(defn jaccard
  "The Jaccard similarity of the sets a and b: the size of their
   intersection over the size of their union, from 0.0 (nothing shared)
   to 1.0 (equal). Two empty sets share nothing and give 0.0. Tokenizing
   text into such sets (which words count, which spellings are one) is
   the caller's."
  [a b]
  (let [a (set a)
        b (set b)
        union (count (into a b))]
    (if (zero? union)
      0.0
      (/ (double (count (filter #(contains? a %) b))) union))))
