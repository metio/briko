<!--
SPDX-FileCopyrightText: The briko Authors
SPDX-License-Identifier: 0BSD
-->

# briko

briko is metio's shared Clojure library. Each namespace is one small, self-contained brick that does a single job from explicit inputs, so projects compose the bricks they need instead of carrying their own copies. *Briko* is Esperanto for brick.

## Depending on briko

briko is consumed as a [tools.deps git dependency](https://clojure.org/reference/deps_edn#deps_git). There is no Maven artifact. Every release is a calendar-versioned tag such as `2026.11.27143022`; pin both the tag and its commit:

```clojure
;; deps.edn or bb.edn
{:deps {io.github.metio/briko {:git/url "https://github.com/metio/briko"
                               :git/tag "2026.11.27143022"
                               :git/sha "<the commit the tag points at>"}}}
```

The repository is public, so resolving it needs no credentials. Both fields matter. The `:git/sha` pins the content, and the `:git/tag` must resolve to the same commit, which tools.deps checks on every resolution. A coordinate without a tag skips that check, and a SHA-256 commit id resolves only beside a tag. Renovate can bump both values together, and `briko.coordinates` checks that a deps.edn or bb.edn pins every git dependency this way.

## Runtime constraints

Every namespace runs under babashka, on the JVM and in a GraalVM native image:

- it uses only classes babashka exposes;
- it compiles without reflection warnings, because a reflective call fails at run time in a native image;
- it depends on nothing beyond Clojure, [babashka.fs](https://github.com/babashka/fs) and [babashka.process](https://github.com/babashka/process). babashka carries both built in; on the JVM they arrive through briko's `deps.edn`. `briko.json`, and `briko.mcp` through it, resolve [cheshire](https://github.com/dakrone/cheshire) when first called: babashka carries it, a JVM consumer declares it, and a native image requires `cheshire.core` and `cheshire.factory` where it is built. `briko.composite` signs the ML-DSA half of its signatures with [BouncyCastle](https://www.bouncycastle.org/) (`org.bouncycastle/bcprov-jdk18on`) on the JVM and in a native image, which the consumer declares and a native image requires as `briko.composite.bc` where it is built; babashka cannot load BouncyCastle and runs the `openssl` program, 3.5 or later, instead. On Linux, on a JVM or in a native image with native access enabled, `briko.composite` may load the host's OpenSSL library `libcrypto.so.3` to verify; a native image that wants this also requires `briko.composite.libcrypto` where it is built.

A function that cannot do its job cleanly throws an `ex-info` whose data carries a stable `:type` keyword, so callers can branch on the failure without parsing messages.

## Namespaces

- `briko.edn` reads EDN from text that may come from anywhere: within a byte limit, valid UTF-8 only, with nesting refused before the recursive reader sees it, every tagged literal refused unless the caller supplies its reader, and exactly one form unless asked otherwise. `write-string` writes EDN that `read-string` reads back to an equal value. The text is the same whatever print vars the calling thread binds, and equals `pr-str` with `*print-namespace-maps*` false for data without hidden code points. Every hidden code point in a string or character (`briko.json/hidden?`) is written as `\uXXXX`. Records, ratios, floats and other objects are refused with `:briko.edn/not-edn`. A keyword or symbol that would not read back as itself, or that holds a hidden code point, is refused with `:briko.edn/unreadable-name`. Nesting and number literals beyond the reader's defaults are refused too. Three refusals relax on request only: `:records :as-maps` writes a record as the map of its fields, `:ratios? true` writes ratios, and `:name-tags` writes an unreadable keyword or symbol under a namespaced tag that `name-readers` reads back. `write-pretty` writes the same values over lines for files people read and diff: deterministic, independent of print vars, one line where a collection fits before `:width` (80) and one item per line where it does not, map entries in the map's own order or sorted by the text of their keys with `:sort-keys? true`, ending with one newline.

```clojure
(require '[briko.edn :as edn])

(edn/read-file ".tool.edn" {:max-bytes 65536 :expect map?})
(edn/read-string text {:readers {'inst #(java.time.Instant/parse %)}})
(binding [*print-length* 2] (edn/write-string {:a/x (range 5) :name "evil\u202e"}))
;; => "{:a/x (0 1 2 3 4), :name \"evil\\u202E\"}"
(edn/write-pretty {:name "tik" :steps ["scoped" "proposed"]} {:width 20})
;; => "{:name \"tik\"\n :steps [\"scoped\"\n         \"proposed\"]}\n"
(edn/write-string (keyword "a b") {:name-tags {:keyword 'my/keyword}})
;; => "#my/keyword \"a b\""
```

- `briko.json` reads JSON from text that may come from anywhere, strictly: RFC 8259 only (no comments, NaN, trailing commas or raw control characters), within a byte limit, valid UTF-8 only, at most 64 levels deep, with number literals of at most 100 characters and no decimal that overflows a double, no object that names a key twice, and exactly one value unless the caller asks for every value of the text, as of JSON Lines. Keys stay strings unless the caller asks for keywords, for every key or only for a set of names. `write-string` prints JSON with every control, format, separator, lone-surrogate, unassigned and default-ignorable code point written as `\uXXXX`, so nothing invisible or terminal-controlling reaches a reader raw while readable text such as `Größe` stays as it is, and refuses a map whose keys print to the same name. Pretty output takes an indentation of 0 to 16 spaces (`:indent`), one line per array element (`:indent-arrays?`) and a key separator of a colon alone, a colon and a space, or a colon between two spaces (`:key-separator`, one of `briko.json/key-separators`), byte-identical to cheshire's printer with the same options. `:escape-hidden? false` leaves hidden code points raw, as plain cheshire writes them, for bytes a format fixes such as an RFC 7638 thumbprint; such output must not reach a terminal or an agent. No refusal carries the input; a position is given as `:line` and `:column`.

```clojure
(require '[briko.json :as json])

(json/parse-string "{\"items\":[1,2]}" {:keys #{"items"} :max-bytes 65536})  ;; => {:items [1 2]}
(json/write-string {:name "evil\u202e"})                                        ;; => "{\"name\":\"evil\\u202E\"}"
(json/write-string {:a [1]} {:indent 2 :key-separator ": " :indent-arrays? true}) ;; => "{\n  \"a\": [\n    1\n  ]\n}"
```

- `briko.clock` is time as a seam. A `Clock` tells the wall-clock time (`wall-ms`, for timestamps and dates a server sends), reads a monotonic counter (`mono-ns`, for durations) and sleeps (`sleep!`); `system` is this machine's. `deadline` is a moment on the monotonic counter, so a step of the system time neither extends nor fires it; `remaining-ms` rounds up, so a deadline with half a millisecond left still has 1 ms and 0 means it has passed, `expired?` says so, and `:none` gives nil, no deadline. Readings wrap rather than overflow, and a timeout is bounded at about 146 years. `briko.http`, `briko.http.json`, `briko.backoff` and the MCP cancellation, logging limiter and stdio shutdown wait take a clock as `:clock`; `briko.process` measures its deadlines on the system clock. `briko.clock.fake/clock` moves only when a test advances it (`advance!`, `advance-ns!`), when code sleeps on it (recorded, `sleeps`; `:on-sleep` acts at each), or with `:tick-ns` at every reading; `set-wall!` steps the wall clock alone, as NTP does.

```clojure
(require '[briko.clock :as clock] '[briko.clock.fake :as fake])

(let [c (fake/clock)
      d (clock/deadline c 10)]
  (fake/advance-ns! c 9500000)
  [(clock/remaining-ms d) (clock/expired? d)])  ;; => [1 false]
```

- `briko.protocol/implements?` tells whether a value implements a protocol, with one answer on the JVM and under babashka. Every brick checks a seam a caller hands in (a `:clock`, `:runner`, `:transport`, `:ops` and the like) with it, so a `reify`, a `defrecord` and a type extended with `extend-protocol` are all accepted on both runtimes. Under babashka `satisfies?` answers false for a reify made before another type implemented the protocol; `implements?` then recognizes the reify by its methods, and refuses one that leaves a method out.

- `briko.backoff` waits between restarts of something that keeps ending, such as a watcher or a reconnecting client: from `:first-ms` (1 s), multiplied by `:factor` (2) after each restart up to `:max-ms` (60 s), and back to `:first-ms` after a run of at least `:stable-ms`. `next-delay` is the pure step and `delays` the sequence; `supervise!` runs a function again and again with those waits on a `briko.clock/Clock`, catching what it throws (except an `InterruptedException` or an `Error`), until `:stop?` accepts a run or the thread is interrupted, and reports each run to `:on-exit`. With `:jitter`, a percentage from 0 to 100, `supervise!` shortens each wait by a random part of up to that share, drawn from a `briko.random/Random` (`:random`, `briko.random/system` by default), so clients that failed together do not all return at once; `jittered` applies it to one wait, `:max-ms` still bounds every wait, and the next wait grows from the computed one. A value `policy` returned is accepted as options again.

```clojure
(require '[briko.backoff :as backoff])

(take 8 (backoff/delays nil))  ;; => (1000 2000 4000 8000 16000 32000 60000 60000)
(backoff/supervise! watch! {:stable-ms 300000 :on-exit #(log/warn "watcher ended" (:runs %))})
(backoff/supervise! reconnect! {:jitter 50})
```

- `briko.random` is randomness as a seam: a `Random` draws an int uniformly below a bound (`below`), `system` draws from one `SecureRandom` made on the first draw (loading the namespace makes none, so a native image initialised at build time carries no seeded generator), and `of` resolves a `:random` option. `briko.random.fake/random` answers each draw from a list of fractions the test chose (0.0 the smallest value, 0.9999 the largest), starting over when they run out, and `draws` lists every `[bound value]`.

- `briko.text` prepares text for a terminal, as pure functions of strings. `strip-escapes` removes escape sequences (colours, cursor motion, OSC strings such as hyperlinks and clipboard writes, control strings), in their 7-bit and 8-bit forms. `printable` turns untrusted text into one safe line: sequences removed, line breaks and tabs turned into spaces, and every other hidden code point (`hidden?`, the set `briko.json` escapes) shown as a visible `\uXXXX`, so `admin\u200B` cannot pass for `admin`. `columns` measures the terminal columns a text takes, wide East Asian characters as two and combining marks and zero-width characters as none, erring wide where terminals disagree; `cut` and `elide` shorten a text to a width at grapheme cluster boundaries, `wrap` word-wraps it, `pad` fills it to a width, `table` aligns rows, `printable-data` makes every string in a structure printable and cut, and `paint` wraps text in an SGR colour. `excerpt` turns untrusted text (a program's stderr, a server's answer, a banner) into one printable line for a message: its head, its tail, or its first or last non-blank line, cut to a number of columns with `…` marking every cut, reading only a bounded window of the text. `duration-text` and `bytes-text` write durations (`1d 4h`, never rounded up) and sizes (`1.5 KiB`, or SI units with `:base 1000`) the same in every locale. `edit-distance` is a Levenshtein distance over code points that stops past a bound, `closest` picks the near names to offer after a typo, and `jaccard` compares token sets.

```clojure
(require '[briko.text :as text])

(text/printable "evil\u202etxt.exe\n\u001b[2J")  ;; => "evil\\u202Etxt.exe"
(text/columns "東京")                                ;; => 4
(text/cut "a long description" 8)                    ;; => "a long …"
(text/elide "sha256-0123456789abcdef" 11)            ;; => "sha25…bcdef"
(text/table [["NAME" :name] ["SIZE" :size]] [{:name "a" :size 1}])  ;; => ["NAME  SIZE" "a     1"]
(text/excerpt stderr {:from :tail :max-columns 200})  ;; => "…fatal: repository not found"
(text/duration-text 5400000)                          ;; => "1h 30m"
(text/bytes-text 1536)                                ;; => "1.5 KiB"
(text/closest "statsu" ["status" "deploy"])           ;; => ["status"]
```

- `briko.process` runs a program as an argv, never through a shell, within a deadline (60 s by default) and with stdout and stderr captured up to a byte limit (1 MiB and 64 KiB). It never throws for a program that cannot be started (exit 127) or that overruns its deadline (exit 124, after its process tree was killed). Its output travels through named pipes, so `mkfifo` must be on the PATH; a run that finds none answers 127. On a JVM with native access enabled for briko (`--enable-native-access=ALL-UNNAMED`, Java 22 or later), the pipes are created in process through `mkfifo(3)` instead, which saves starting a program per run; without it the JVM would print a warning on the first call, so briko then uses the program.

```clojure
(require '[briko.process :as process])

(process/run ["git" "status" "--porcelain"] {:dir repo :timeout-ms 10000 :unset-env ["GIT_DIR"]})
;; => {:exit 0 :out "..." :err "" :timed-out? false :launched? true
;;     :out-truncated? false :err-truncated? false}
```

  Each relaxation of those defaults is an option the caller names. `:timeout-ms :none` runs without a deadline, for builds and clones; interrupting the waiting thread still kills the tree. `:err-keep :tail` (or `:out-keep :tail`) keeps the last bytes of a stream past its limit instead of the first, where a failed build writes its error. `:out {:file path}` writes stdout into a file, created owner-only or truncated, never through a symbolic link; it still travels through the pipe, so a detached child holding stdout makes the run 124 and nothing reaches the file after `run` returned, and the result carries `:out-bytes` and `:out-error` instead of `:out`. `:in {:file path}` reads stdin from a regular file and `:in :tty` from the controlling terminal, answering 127 where there is none. A limit or keep option for a stream that is not captured is refused.

```clojure
(process/run ["cargo" "build"] {:dir crate :timeout-ms :none :err-keep :tail})
(process/run ["zstd" "--decompress" "--stdout" archive] {:out {:file target} :timeout-ms 600000})
(process/run ["stty" "size"] {:in :tty})
```

  `:on-start` receives `{:pid … :stop (fn [])}` once the program has started. `:stop` kills the program, its tree and every holder of its output as a timeout does, from any thread, so a JVM shutdown hook can end a run in flight; the run then returns the program's exit (137 after SIGKILL) with `:stopped? true`, a key every result of a run with `:on-start` carries. `:stop` is idempotent and does nothing once the run has returned. A callback that throws has the program stopped and `run` refuses with `:briko.process/on-start-failed`.

```clojure
(def running (atom nil))
(.addShutdownHook (Runtime/getRuntime) (Thread. (fn [] (when-let [h @running] ((:stop h))))))
(process/run ["make" "release"] {:timeout-ms :none :on-start (fn [handle] (reset! running handle))})
```

  `start` runs a program alongside the caller, such as an SSH tunnel or a port-forward, through the same named pipes, and returns a handle `{:pid … :launched? …}`. The program has no deadline; its output is read all the time and only the last 64 KiB of each stream are kept (`:max-out-bytes`, `:max-err-bytes`), or stdout goes to `{:file path}`. `output` returns what was kept, `alive?` whether it runs. `wait-ready` waits until a line of output matches `:pattern` (on `:out` or `:err`) or a `:port` on the loopback interface accepts, within `:timeout-ms` (30 s by default, never unbounded), and optionally that the program still runs `:settle-ms` later; it refuses with `:briko.process/exited-before-ready` (data `:exit`) or `:briko.process/ready-timeout` and closes the program first unless `:close-on-refusal? false`. `close` kills the program, its tree and every holder of its output, is idempotent, and returns the exit (137 after SIGKILL, the program's own when it had exited). One JVM shutdown hook stops every started program still running, unless it was started with `:stop-on-exit? false`. A program that cannot be started, also for want of `mkfifo`, gives a handle with `:launched? false` that `close` answers with 127.

```clojure
(let [tunnel (process/start ["ssh" "-N" "-o" "ExitOnForwardFailure=yes" "-L" (str "127.0.0.1:" port ":forge:443") host])]
  (try
    (process/wait-ready tunnel {:port port :settle-ms 1000 :timeout-ms 15000})
    (call-forge port)
    (finally (process/close tunnel))))
```

  The same hook stops a run in flight, unless it was called with `:stop-on-exit? false`.

  Every stop (a deadline, an interruption, `:stop`, a throwing line or text callback, `close` and the JVM's exit) sends SIGKILL at once by default. With `:stop-grace-ms`, on `run` and `start`, it sends SIGTERM first, to the program, every descendant seen and every holder of its output, and SIGKILL only to whatever is still alive once all of them have exited or the grace has passed, so a program that removes its temporary files from a shutdown hook or a shell trap can do so. The run then answers the program's own exit (143 after SIGTERM, or what its handler chose; 124 still for a deadline), and the JVM's exit sends every SIGTERM before it waits, so it waits for the longest grace rather than their sum. `briko.process.fake` scripts how a program answers SIGTERM with `:on-term` (`:exit`, an exit code, or `:ignore`).

```clojure
(process/run ["tik" "probe"] {:timeout-ms 600000 :stop-grace-ms 5000 :on-out-line log!})
```

  Streams need not pass through this process. `:in :inherit` reads this process's stdin, `:out` and `:err` take `:inherit` (this process's stream, such as the operator's terminal) or `:discard` (the null device), and the deadline, the tree kill and the shutdown hook still apply. Discarded output also lets a program leave a daemon behind, such as a clipboard server, without that daemon holding the run open; the result then has `:out nil`. `:on-out-line` and `:on-err-line` hand each line of a captured stream (or of stdout to a file) to a function as it arrives, without its line end and with a last line without a newline handed over at the end; a line longer than `:max-line-bytes` (64 KiB) is cut at a whole UTF-8 character. `:on-out-text` and `:on-err-text` hand each piece of a captured stream's text to a function as soon as it was read, so a progress line or a prompt without a line end reaches the operator at once; the pieces joined are the whole stream, decoded as UTF-8 with a character split between two reads held back until it is complete and malformed bytes replaced by U+FFFD. A line or text callback that throws gets nothing more and has the program stopped; `run` then refuses with `:briko.process/on-line-failed` and `start`'s `output` carries `:on-line-failed? true`. `:env` gives the program exactly the environment it names and nothing of this process's, and is refused together with `:extra-env` or `:unset-env`.

```clojure
(process/run ["kubectl" "edit" "deployment/web"] {:in :inherit :out :inherit :err :inherit :timeout-ms :none})
(process/run ["xclip" "-selection" "clipboard"] {:in secret :out :discard :err :discard :timeout-ms 5000})
(process/run ["make" "test"] {:on-out-line #(log/info %) :on-err-line #(log/warn %) :err-keep :tail})
(process/run ["helper"] {:env {"PATH" "/usr/bin:/bin" "HOME" home}})
```

  Both `run` and `start` take the `briko.process/Runner` that runs the program as `:runner`; nil means `briko.process/local-runner`, which runs it on this host. The argv and options are checked before the runner is called, so every runner refuses the same calls, and a wrapper that logs or refuses calls before handing them to `local-runner` is one `reify`.

- `briko.process.fake` is a scripted `briko.process/Runner` for tests. Rules pair a matcher (an exact argv vector or a predicate of the argv) with a response (a partial result map, or a function of the argv and the options); the first match answers, and a call no rule matches is refused with `:briko.process.fake/unscripted`. `timed-out` and `not-launched` script exits 124 and 127, `:ports` the loopback ports a started program accepts for `wait-ready`. Results are built by the same functions as real ones, so they carry the same keys, limits and decoding, and stdout to `{:file path}` is written. `calls` returns every call with its argv and the options the runner received, so a test asserts that a program ran with the terminal or with exactly some environment from them. The scripted `:out` and `:err` are handed to the line and text callbacks as a real program's would be, and a callback that throws refuses the run or stops the started program the same way.

```clojure
(require '[briko.process.fake :as fake])

(let [runner (fake/runner [[["git" "branch" "--show-current"] {:out "main\n"}]
                           [#(= "kubectl" (first %)) {:exit 1 :err "Forbidden"}]
                           [["ssh" "-N" "bastion"] {:out "ready\n" :ports #{8443}}]])]
  (process/run ["git" "branch" "--show-current"] {:runner runner})
  ;; => {:exit 0 :out "main\n" :err "" :timed-out? false :launched? true
  ;;     :out-truncated? false :err-truncated? false}
  (map :argv (fake/calls runner)))
;; => (["git" "branch" "--show-current"])
```

- `briko.process.output` holds what `briko.process` and `briko.process.fake` share: the bounded sinks a stream's bytes go into, the line logs a ready pattern is matched against, and the functions that build result maps. Callers of `briko.process` do not need it.

```clojure
(require '[briko.process.output :as po])

(po/launch-failure "could not run the program: not found" {})
;; => {:exit 127 :out "" :err "could not run the program: not found" :timed-out? false
;;     :launched? false :out-truncated? false :err-truncated? false}
```

- `briko.terminal` decides how to write to a terminal: `terminal?` whether a standard stream is one (through `/proc/self/fd`; a stream it cannot tell counts as none), `color?` whether to colour it (a non-empty `FORCE_COLOR` forces colour, a non-empty `NO_COLOR` or `TERM=dumb` turns it off, otherwise a terminal is coloured), and `width` how many columns to fill (`COLUMNS` or other named variables, then `stty size` on the controlling terminal through `briko.process`, then a fallback), and `attended?` whether an operator is there to answer (stdin and stderr both terminals; a stream it cannot tell counts as unattended unless the caller passes `:when-unknown :console`, which lets the runtime's console decide). Every decision reads the world through the `Terminal` protocol, afresh on each call; `briko.terminal.fake/terminal` scripts one for tests and records what it was asked.

```clojure
(require '[briko.terminal :as terminal] '[briko.terminal.fake :as fake])

(terminal/color? :stdout)                               ;; => true on a terminal, false into a pipe
(terminal/width {:env ["TOOL_WIDTH" "COLUMNS"] :fallback 80})
(terminal/color? :stderr {:terminal (fake/terminal {:env {"NO_COLOR" "1"} :tty {:stderr true}})})  ;; => false
```

- `briko.prompt` asks the operator at the terminal: `ask` a line, `ask-secret` a line typed with echo off, `confirm?` a y/N question that is yes only for `y` or `yes`, and `typed?` a deliberate word such as `yes` or a cluster name. Nothing is shown and `:briko.prompt/unattended` is thrown unless `briko.terminal/attended?` holds, and the real `Console` reads and writes `/dev/tty`, so a pipe feeding stdin cannot answer for a person; `:when-unknown :console` passes on to `attended?` where the streams cannot be told. An answer is one line of at most `:max-bytes` (4096) of valid UTF-8 without control characters; the end of input, a longer line (whose rest is read and discarded) and anything else are refused, and a confirmation or a typed word counts them as no. The question is shown as one printable line, and no refusal carries the answer. `briko.prompt.fake/console` answers from a list and records what was shown and read.

```clojure
(require '[briko.prompt :as prompt])

(when-not (prompt/confirm? (str "Sign all " n " as " who "?"))   ;; shows "Sign all 3 as claude? [y/N] "
  (throw (ex-info "declined" {})))
(prompt/typed? "Type 'yes' to proceed:" "yes")
```

- `briko.finder` lets the operator pick one (`pick-one`) or several (`pick-many`) of a list of candidates of any kind, in fzf or sk or, where neither is on the PATH, from a numbered list read through `briko.prompt`. Each candidate is shown as one row, its `:label` (a string or a vector of column strings) made printable and cut to 500 columns, so a name holding a line break, a tab or an escape sequence can neither split into two rows nor draw on the terminal; a choice is mapped back by row position, never by the text the finder printed, so candidates with equal labels stay distinct. The finder program runs through `briko.process` with the rows on stdin, stderr and the terminal left to it and no deadline; `:query`, `:prompt`, `:auto-select?` and a `:preview` command (with `{}` for the row) are passed on. Nothing is shown and `:briko.finder/unattended` is thrown unless `briko.terminal/attended?` holds; more than 100000 candidates, a failing program and a reply naming rows it was not given are refused. `briko.finder.fake/finder` answers picks from a list and records the rows it was shown.

```clojure
(require '[briko.finder :as finder])

(finder/pick-one pods {:label :name :prompt "pod" :query typed :preview "kubectl describe pod {}"})
(finder/pick-many packages {:label (fn [p] [(:name p) (:description p)])})  ;; two columns
```

- `briko.git` runs git through `briko.process` so that it never waits for a human: stdin closed, `GIT_TERMINAL_PROMPT=0`, no askpass program (`GIT_ASKPASS` empty, `SSH_ASKPASS` removed, `SSH_ASKPASS_REQUIRE=never`), `GCM_INTERACTIVE=never`, `GIT_EDITOR=:`, `GIT_PAGER=cat`, `LC_ALL=C`, and ssh in batch mode unless the user set `GIT_SSH`, `GIT_SSH_COMMAND` or `core.sshCommand` (also as a `git clone -c` value), and a variable the call unsets does not count. A call has no deadline and keeps 64 MiB of stdout and the last 64 KiB of stderr unless the caller says otherwise. `git` returns the result map of `briko.process/run`; `git!` returns stdout untrimmed, or throws `:briko.git/failed` (data `:exit`, `:subcommand` and a bounded, printable `:err` excerpt) or `:briko.git/truncated` for stdout cut at its limit. The system and global git config stay in effect. Every call takes the `:runner` of `briko.process`, and the environment its decisions read is the `:env` option, so tests pass a map and a `briko.process.fake`. `operand` refuses a ref or URL that starts with `-`; a path goes after `--`. `parse-url` reads scp-style, `ssh://` and `https://` remotes into `{:scheme :user :host :port :path}` and refuses local paths and `file://` (unless `:allow-local? true`), unencrypted schemes, every `transport::address` and other remote-helper URL, and a password in the URL. `clone-url` writes a repository record's URL. The read-only queries `rev`, `current-branch`, `common-dir`, `work-tree?`, `ancestor?`, `changes`, `clean?` and `tracked?` run `git -C dir …` with a 60 s deadline, no optional locks, no lazy fetch, literal pathspecs and without `GIT_DIR` and the other variables that would point git at another repository; each answers "no" as nil or false and throws `:briko.git/not-a-repository`, `:briko.git/failed` or `:briko.git/unexpected-output` otherwise, and passes a revision after `--end-of-options` and a path after `--`.

```clojure
(require '[briko.git :as git])

(git/git! ["-C" "/src/briko" "rev-parse" "HEAD"])
;; => "f0f4eeec59a8468bf5caf8cbfd130fd51c79ac28\n"
(git/git! ["-C" "/src/briko" "add" "--" "-odd-name"])
(git/git! ["ls-remote" "--refs" (git/operand url)])
(git/parse-url "git@github.com:metio/briko.git")
;; => {:scheme "ssh" :user "git" :host "github.com" :port nil :path "metio/briko"}
(git/clone-url {:host "github.com" :path "metio/briko"})
;; => "github.com:metio/briko"
(git/current-branch "/src/briko")
;; => "main", nil when HEAD is detached
(git/rev "/src/briko" "origin/main^{commit}")
;; => "f0f4eeec59a8468bf5caf8cbfd130fd51c79ac28", nil when it names nothing
(git/changes "/src/briko" {:untracked :normal})
;; => [{:status "R " :path "new" :from "old"} {:status "??" :path "notes/"}]
```

- `briko.ssh-tunnel` holds an SSH local port forward open, `ssh -N -L 127.0.0.1:<port>:<target> -- <destination>` on a free loopback port, started and awaited through `briko.process` until the port accepts and ssh still runs a second later. ssh runs with `BatchMode`, `ExitOnForwardFailure`, keepalives, no agent or X11 forwarding and no connection sharing, so the forward ends with the ssh process `close` stops. The tunnel map holds `:ssh`, `:target` and optionally `:ssh-port`, and no ssh option: a destination or host starting with `-` or holding whitespace is refused. A port another program takes before ssh binds it is replaced by a fresh one, up to three in all, each chosen through the `briko.net/Ports` given as `:ports`; any other early exit is refused with `:briko.ssh-tunnel/exited` and the last line of ssh's stderr, made printable. `:runner` takes a `briko.process/Runner`, such as `briko.process.fake`.

```clojure
(require '[briko.ssh-tunnel :as tunnel])

(tunnel/with-tunnel {:ssh "admin@git.example.org" :target "localhost:443"}
  (fn [port] (http/request :get "https://git.example.org/api/v4/projects" (tunnel/connect-to port))))
```

- `briko.ssh` builds the argv of an ssh command that runs one command on a remote host, unattended: `exec-argv` takes a destination (`host` or `user@host`, refused when it starts with `-` or holds whitespace or control characters, and placed after `--`), the remote command as an argv and options as data (port, `-F` config, connect timeout, keepalives, connection sharing, `-q`, the remote login shell). ssh joins the remote command into one string the remote shell splits again, so each word is quoted through `briko.shell`; a value with spaces, quotes or `$(...)` reaches the remote program as one word. The defaults add `-T -a -x`, `BatchMode`, a 5 s connect timeout, keepalives and no connection sharing. `destination?` and `host?` are the checks `briko.ssh-tunnel` uses too.

```clojure
(require '[briko.ssh :as ssh])

(ssh/exec-argv "admin@node-1" ["vtysh" "-c" "show evpn mac vni 4208"])
;; => ["ssh" "-T" "-a" "-x" "-o" "BatchMode=yes" ... "--" "admin@node-1" "vtysh -c 'show evpn mac vni 4208'"]
```

- `briko.shell` quotes text for a shell to read back literally. `quote-sh` always single-quotes a word for sh, bash, dash and zsh; `quote-sh-if-needed` leaves a word bare when it holds only characters no shell treats specially, so recorded commands stay readable; `quote-fish` quotes for fish. `command-line` joins an argv into one line of such words, quoting a first word that holds `=` or is a reserved word such as `if`, so the shell runs it as the command, and `export-sh` and `export-fish` write a line that exports a variable, refusing a name that is not `[A-Za-z_][A-Za-z0-9_]*`. A word holding NUL or a surrogate standing alone has no form a shell reads back and is refused. Nothing here writes double quotes, where `$VAR` would still expand. Running a program never needs this: `briko.process` passes an argv without a shell.

```clojure
(require '[briko.shell :as shell])

(shell/quote-sh "it's")                          ;; => "'it'\\''s'"
(shell/command-line ["kubectl" "logs" "-l" "app=web x"])  ;; => "kubectl logs -l 'app=web x'"
(shell/export-fish "PATH" "/opt/a b/bin")         ;; => "set --global --export PATH '/opt/a b/bin'"
```

- `briko.template` fills `{key}` placeholders (or `{{key}}` with `:delimiters :double`) in a string or in each element of an argv, in one pass: the text a value brings in is never read again, so a value holding `{other}` arrives verbatim and a title a third party writes cannot pull another value in. A placeholder naming a key the values (or `:keys`) do not hold is refused, unless `:unknown :keep`; a known key without a value is refused; text between braces that is not a key, such as JSON, stays. `render-argv` keeps one argument per element. `placeholders` and `check` read a template when a configuration is loaded, before any value exists. Templates and results are bounded by `:max-chars` (128 Ki characters).

```clojure
(require '[briko.template :as template])

(template/render-argv ["notify-send" "{title}"] {:title "x {stage} $(id)"})  ;; => ["notify-send" "x {stage} $(id)"]
(template/check "pass show {path} {folder}" #{:path :field})                  ;; throws :briko.template/unknown-key
```

- `briko.secret` resolves secrets named in configuration at the moment of use: `{:env "NAME"}`, `{:file "/path"}`, `{:credential "NAME"}` (systemd credentials) and `{:command ["pass" "show" "x"]}`. An unset variable, a missing file, an empty or blank value and a command that fails or overruns its deadline are refused; no refusal carries the secret or the command's output. A `:command` runs through the `briko.process` runner given as `:runner`, so tests script it with `briko.process.fake`.

```clojure
(require '[briko.secret :as secret])

(secret/resolve-secrets nil {:url "https://example.org/hook"
                             :headers {"Authorization" {:command ["pasejo" "secret" "show" "--line" "1" "api/x"]}}})
(secret/materialize-file "ssh key" {:credential "signing-key"} private-dir "signing-key")
(secret/resolve1 "token" {:command ["pass" "show" "forge"]}
                 {:runner (fake/runner [[["pass" "show" "forge"] {:out "s3cret\n"}]])})  ;; => "s3cret"
```

- `briko.sshsig` verifies OpenSSH detached signatures (the SSHSIG format of `ssh-keygen -Y sign`) in process, against allowed-signers text, for `ssh-ed25519` keys and Ed25519 security keys. A security-key signature counts only when the key reports a touch. The `valid-after`/`valid-before` window of an allowed-signers line is judged at the `:verify-time` the caller gives, a `java.time.Instant`, with both bounds inclusive to the second, as `ssh-keygen -Overify-time` judges it. Without a `:verify-time`, or with a bound that has no `Z` suffix and so depends on the reader's time zone, a line with a window is answered `:briko.sshsig/unsupported`, as are other key types and unknown hashes, instead of false. Write the bound that retires a key with a `Z`, so a host without `ssh-keygen` can judge it. The window is only as trustworthy as the time: a time the signer chose lets the holder of a retired key backdate a signature.

```clojure
(require '[briko.sshsig :as sshsig])

(sshsig/verify allowed-signers-text message-bytes armored-signature "alice" "my-app-event")
;; => true, false or :briko.sshsig/unsupported
(sshsig/verify "alice valid-before=\"20260601Z\" ssh-ed25519 AAAA…" message-bytes armored-signature "alice" "my-app-event"
               {:verify-time (java.time.Instant/parse "2026-05-31T12:00:00Z")})
```

- `briko.composite` signs and verifies RFC 10073 composite ML-DSA signatures on the row `id-MLDSA87-ECDSA-P384-SHA512` (OID 1.3.6.1.5.5.7.6.49): ML-DSA-87 and ECDSA P-384 both sign the RFC's message representative under the caller's context string, and a signature counts only when both halves verify. Keys and signatures are the RFC's raw encodings: a 2689-byte public key, a 96-byte private key and a signature of 4635 to 4731 bytes. A scheme is a value the caller names, never a tag read from input. The ECDSA half signs on the JDK, which draws each nonce from a `SecureRandom` and computes the SHA-512 pre-hash. It verifies on the host's OpenSSL `libcrypto.so.3`, 3.0 or later, called in process, where the process finds one that gives the known answers, and on the JDK otherwise: under babashka, on macOS, without `--enable-native-access=ALL-UNNAMED`, with `:backend :openssl`, and with `:classical :jdk`. `classical-verifier` tells which, and why. The ML-DSA half runs on BouncyCastle (`:bouncycastle`, the JVM and native images), the `openssl` program (`:openssl`, what babashka signs with) or `briko.ml-dsa` (`:pure`, verification only, what babashka verifies with), so the two halves never share an implementation. The `:openssl` backend asks the openssl on the PATH once whether its `pkeyutl` runs `-rawin` and refuses with `:briko.composite/backend`, naming the program and its version, when it does not, as LibreSSL, the `/usr/bin/openssl` of macOS, would report every valid signature as not verifying. The ECDSA half must be exact DER. `verify` answers false for every malformed input. `generate-key` makes both halves together, `public-key` derives the public key of a private one, `fingerprint` is the hex SHA-256 of the raw public key, and a key file is a PEM `PRIVATE KEY` (PKCS#8, version 0, the composite OID, the RFC 10073 private key), written `rw-------` and read only when neither group nor others may read it. The suite checks every function against the RFC's test vectors.
- `briko.ml-dsa` verifies FIPS 204 ML-DSA-87 signatures in pure mode under a context string, and `briko.slh-dsa` FIPS 205 SLH-DSA-SHA2-256s ones, in Clojure on the JDK alone, so babashka and the JVM give the same verdicts with neither BouncyCastle nor openssl. Both only verify: `verify-87` and `verify-sha2-256s` take bytes and answer a boolean, false for every malformed input. ML-DSA needs SHAKE128 and SHAKE256 of any output length, which the JDK does not offer, so `briko.ml-dsa` carries its own Keccak. The suite runs NIST's ACVP sigVer vectors of both (`test/acvp`) and the RFC 10073 vectors of ML-DSA-87 on both runtimes, and on the JVM checks both against BouncyCastle's signatures and single-bit mutations of them.

```clojure
(require '[briko.composite :as composite])

(def scheme composite/mldsa87-ecdsa-p384-sha512)
(def k (composite/generate-key scheme))         ;; => {:private-key <96 bytes> :public-key <2689 bytes>}
(composite/write-private-key! scheme "/path/to/key.pem" (:private-key k))
(def sig (composite/sign scheme (composite/read-private-key scheme "/path/to/key.pem") "my-app-event" message-bytes))
(composite/verify scheme (:public-key k) "my-app-event" message-bytes sig)  ;; => true
(composite/fingerprint scheme (:public-key k))  ;; => "3f1c…", 64 hex digits
```

- `briko.composite.signers` reads and writes the lines of an allowed-signers style file that grant a composite public key to one principal for an exact list of context strings: `<principal> namespaces="<ctx>,<ctx>" mldsa87-p384 <base64> [comment]`, and the public key line `mldsa87-p384 <base64> [comment]`. The caller passes its own set of context strings to every function that judges a line, so applications sharing the format grant only their own contexts. The principal is one plain name (letters, digits and `._@+-`), each namespace is listed exactly and must belong to the caller's set, the base64 must be the canonical text of a 2689-byte key, and a key named on two lines grants nothing on either. A composite line takes no validity window: one with `valid-after` or `valid-before` is broken. A broken line is reported as `{:error … :reason …}` and leaves the other lines standing; OpenSSH lines, comments and blank lines are left to their own readers, and `briko.sshsig` skips the composite lines. `verify` and `find-signer` check a composite signature against the keys a file grants to a principal for one context. Each application reads its own file under its own contexts, where a key on another application's lines is invisible, so `shared-keys` finds the keys that several files name, on any line whatever its principal and namespaces, and `names-key?` tells a key generator whether another application's file already names a key: the check that keeps a key dedicated to one application.

```clojure
(require '[briko.composite.signers :as signers])

(def contexts #{"my-app-event" "my-app-anchor"})
(signers/signers-line "alice" ["my-app-event"] (:public-key k) contexts)
;; => "alice namespaces=\"my-app-event\" mldsa87-p384 …"
(def s (signers/read-signers (slurp "/path/to/signers") contexts))  ;; => {:signers [...] :errors [...]}
(signers/keys-for s "alice" "my-app-event")                          ;; => [<2689 bytes>]
(signers/verify s "alice" "my-app-event" message-bytes sig)          ;; => true
(signers/shared-keys {:tik (slurp "actors") :kajero (slurp "signers")})
;; => [{:fingerprint "…" :lines {:tik [3] :kajero [1]}}]
```

- `briko.ssh-sign` signs bytes through `ssh-keygen -Y sign` and verifies them: in process through `briko.sshsig` where it can, through `ssh-keygen -Y verify` for the key types it cannot judge. A verdict is true, false, or nil when neither could judge. The verifying functions take a `:verify-time` at which a line's validity window is judged, in process or by `ssh-keygen` through `-Overify-time`; without one `ssh-keygen` judges it at the current time. The signing namespace is always an explicit argument. `generate-key!` makes an Ed25519 (or ECDSA or RSA) key pair through `ssh-keygen` in an existing directory, refusing a name at which anything exists, a symbolic link included: ssh-keygen writes into a private directory inside it and each file is hard-linked to its name, so the private key is owner-only from the start and nothing planted meanwhile is replaced or written through. The comment is empty and the passphrase empty unless given; a passphrase reaches ssh-keygen on stdin, never on its command line. `with-temporary-key` hands a throwaway key pair to a function and removes it afterwards, also when the JVM exits or SIGTERM, SIGINT or SIGHUP ends it while the function runs; only a death that runs no shutdown hook, such as SIGKILL, leaves the key behind. Every function takes a `briko.process/Runner` as `:runner`.

```clojure
(require '[briko.ssh-sign :as ssh-sign])

(def sig (ssh-sign/sign-bytes "/path/to/key" message-bytes "my-app-event"))
(ssh-sign/verify-bytes "/path/to/allowed_signers" message-bytes sig "alice" "my-app-event")
(ssh-sign/fingerprint (ssh-sign/pubkey "/path/to/key"))  ;; => "SHA256:..."
(ssh-sign/generate-key! "/path/to/dir" {:comment "my-app"})
;; => {:key-file "/path/to/dir/id_ed25519" :pubkey-file "/path/to/dir/id_ed25519.pub"
;;     :pubkey "ssh-ed25519 AAAA... my-app"}
(ssh-sign/with-temporary-key (fn [{:keys [key-file]}] (ssh-sign/sign-bytes key-file message-bytes "my-app-batch")))
```

- `briko.mcp` handles the messages of a Model Context Protocol server, whatever carries them: the legacy `initialize` handshake and the modern revisions whose every request names its version and capabilities in `_meta`, the header check of modern Streamable HTTP requests (including the `Mcp-Param-*` headers of tool parameters annotated with `x-mcp-header`) and of the legacy `MCP-Protocol-Version` header, and request dispatch. It speaks revision 2026-07-28 and the legacy revisions 2025-11-25, 2025-06-18, 2025-03-26 and 2024-11-05, answering `initialize` in the client's revision when it is one of them, and lists all of them in `server/discover`. A server is composed from features, each a map of capabilities, method handlers, notification handlers and a `:context` function every request passes through before its handler: `tools` builds the feature of a tool registry, and checks every call against the tool's input schema (unknown, missing and mistyped parameters, and any other keyword `briko.json-schema` validates, are a tool error the model can correct) before the tool runs, and checks the structured content of a tool with an `outputSchema` against it (a result that does not fit answers -32603); `briko.skill-catalog` builds the one of a skill catalog. Every list answers in one page and refuses a cursor with -32602, and every cacheable result carries the server's `:cache` hints (`ttlMs`, `cacheScope`). A notification gets no response, and a failing handler answers with a JSON-RPC error instead of ending the session. Messages are read and written by `briko.json`: a message, as text or as bytes, is exactly one JSON value of valid UTF-8 within `:max-message-bytes` (16 MiB by default), without duplicate keys, nesting over 64 levels or number literals over 100 characters, and anything else answers -32700 with a message and `data.rule` naming the rule it broke, never the text. `write-response` writes an answer with hidden code points escaped, and answers -32603 for a result JSON cannot hold. `briko.mcp.stdio` and `briko.mcp.http` carry the messages.

```clojure
(require '[briko.mcp :as mcp])

(def server
  (mcp/server {:server-info {:name "demo" :version "1"}
               :cache {:ttlMs 300000 :cacheScope "public"}
               :features [(mcp/tools
                           [{:name "echo" :description "Echoes text."
                             :annotations {:readOnlyHint true}
                             :inputSchema {:type "object" :properties {:text {:type "string"}} :required ["text"]}
                             :call (fn [args _request] {:text (get args "text")})}])]}))

(let [{:keys [response status]} (mcp/handle-line server line {:headers lower-cased-headers
                                                               :max-message-bytes 1048576})]
  (when response (mcp/write-response response)))
```

- `briko.mcp.prompts` builds the prompts feature: `prompts/list` lists the definitions as given, and `prompts/get` checks the arguments (undeclared, missing required and non-string values answer -32602, as does an unknown prompt) before the definition's `:get` runs, and answers -32603 for a result whose messages are not well formed.
- `briko.mcp.completion` builds the completion feature: `completion/complete` asks the completer the application names for a prompt's or resource template's argument, answers at most 100 suggestions with `hasMore` and `total`, and -32602 for a reference to a prompt or template it does not name.

```clojure
(require '[briko.mcp.prompts :as prompts] '[briko.mcp.completion :as completion])

(mcp/server {:server-info {:name "demo" :version "1"}
             :features [(prompts/feature [{:name "review" :arguments [{:name "code" :required true}]
                                           :get (fn [{:strs [code]} _]
                                                  {:messages [{:role "user" :content {:type "text" :text code}}]})}])
                        (completion/feature {:prompts {"review" {"code" (fn [typed _ _] [(str typed "()")])}}})]})
```

- `briko.json-schema` validates JSON values against JSON Schema 2020-12 for the keywords it lists (types, enums, object, array, string and number bounds, `allOf`/`anyOf`/`oneOf`/`not`, local `$defs` references), and refuses at `compile` a schema naming any other keyword, dialect or a remote `$ref`, so every schema it takes is validated completely. Depth, subschema count and the number of errors are bounded, and `:max-depth` is at most `max-depth-limit` (64), so no schema or value walks past a default thread stack. Numbers compare exactly, ratios included.

```clojure
(require '[briko.json-schema :as json-schema])

(json-schema/errors (json-schema/compile {:type "object" :required ["id"]}) {"name" "x"})
;; => [{:path [] :keyword "required" :message "the property id is required"}]
```

- `briko.mcp.stdio` serves a `briko.mcp` server over stdin and stdout, one message per line. Lines are read as bytes through a `Port` protocol (`system-port` in production, `briko.mcp.stdio.fake/port` in tests), at most `:max-message-bytes` of a line are held, and a line that is too long or not valid UTF-8 answers -32700 while the next line is read as usual.

```clojure
(require '[briko.mcp.stdio :as stdio])

(stdio/serve server {:max-message-bytes 1048576})
```

  With an `:inflight` registry, every request runs on a thread of its own (a `subscriptions/listen` without a deadline) while the next line is read, a handler's notifications are written as lines before its answer, `notifications/cancelled` reaches the request it names, and a request past the registry's deadline answers -32603. With a `:sessions` registry, the connection is one legacy session. `briko.mcp.stdio.fake/pipe` feeds lines while the server runs.

- `briko.mcp.http` answers one request on a Streamable HTTP endpoint, for any HTTP server: `exchange` takes `{:method :headers :body}` and returns `{:status :headers :body}`. It runs the caller's `:guard` first, answers 405 to anything but POST and 413 to a body over `:max-message-bytes`, and a notification 202 without a body; `:new-session` sets `Mcp-Session-Id` on a legacy `initialize`. The guard composes from `briko.loopback`. `serve!` answers through a `Responder` and may stream; `handler` wraps it for a server whose handler returns a response map, answering through `whole-responder` (an event stream becomes one `text/event-stream` body) on the calling thread, with a ring `:request-method` accepted for `:method`. `loopback-guard` is the guard of a loopback MCP endpoint: 403 for a foreign Origin before 401 without the bearer token, or the whole `briko.loopback/guard` first with `:check-host? true`. Under an in-flight registry a request with a legacy session is keyed by that session, so `notifications/cancelled` on the session cancels it, and one without a session by a scope of its own HTTP request, so two clients sending the same id neither collide nor cancel each other.

```clojure
(require '[briko.loopback :as loopback] '[briko.mcp.http :as http])

(def cfg (loopback/config {:host "127.0.0.1" :port 7777 :max-body-bytes 1048576}))
(http/exchange server {:method "POST" :headers lower-cased-headers :body input-stream}
               {:guard #(or (loopback/guard cfg %) (loopback/bearer-refusal token %))
                :max-message-bytes 1048576})
```

  `serve!` answers the same requests through a `Responder` the caller implements over its HTTP server (`briko.mcp.http.fake/responder` in tests). A request whose handler sends notifications is answered with an event stream, when the client takes one: the notifications, then the response. A `:signal` token the caller cancels on disconnect cancels a modern request, as does a stream the client has closed, and `:inflight` lets a `notifications/cancelled` in another POST reach a running request. With `:sessions`, a legacy `initialize` mints `Mcp-Session-Id`, other legacy requests must name a live session (400 without one, 404 for an unknown one), and DELETE ends it.

```clojure
(http/serve! server request responder
             {:guard (constantly nil) :inflight registry :sessions sessions :signal disconnect-token})
```

- `briko.mcp.client` is a client of an MCP server over Streamable HTTP, for every revision `briko.mcp` serves. `connect!` opens the session of a legacy revision, `request!` and `notify!` send one message, and `close!` ends the session. Every message has a deadline and a size limit, and a `:signal` token cancels a request. `:headers` is a function called before every HTTP request, retries included, with the exact body bytes, so it can sign them or refresh a short-lived credential. A message is sent again at most once after a 401 and once after its session ended, in a new session that concurrent requests share.

```clojure
(require '[briko.mcp.client :as client])

(def c (client/client {:url "https://notes.example/mcp"
                       :client-info {:name "demo" :version "1"}
                       :headers (fn [{:keys [body]}] {"Authorization" (str "Bearer " (fresh-token))
                                                      "X-Signature" (sign body)})}))
(client/connect! c)
(client/request! c "tools/call" {:name "search" :arguments {:q "x"}} {:timeout-ms 20000})
;; => {:response {"jsonrpc" "2.0" "id" 2 "result" {...}} :text "{...}" :status 200 :ran :yes}
;; => {:failed :unreachable :status nil :ran :no}
(client/close! c)
```

  A result never throws for what the server or the network did. `:ran` tells whether the server ran the request (`:yes`, `:no`, or `:unknown` when in doubt, as after a timeout, a cancellation or a broken connection), so a caller knows what is safe to send again.

- `briko.mcp.proxy` serves an MCP server behind a Streamable HTTP endpoint over stdio, so a process in an agent's own account can add the credential or the signature the agent's MCP client cannot make. A `:handler` runs for every request but `initialize`: it forwards the message, changed or not, answers it itself, or refuses it with `briko.mcp/rpc-error!`, and may call the endpoint first through the `:call` of its context. `request-transform` wraps a plain function of the message, and `merge-meta` adds to its `_meta`.

```clojure
(require '[briko.mcp.proxy :as proxy])

(proxy/serve {:url "https://notes.example/mcp" :headers sign-headers})
(proxy/serve {:url "https://notes.example/mcp"
              :headers sign-headers
              :handler (fn [{:keys [call]} message]
                         (let [{:keys [response]} (call {"method" "tools/call" "params" {"name" "head"}})]
                           {:forward (proxy/merge-meta message {"example/base" (get-in response ["result" "head"])})}))})
```

  Events are written as they arrive, requests run at once up to `:max-requests` (16) and are answered in the order they finish, and `notifications/cancelled` ends the calls of the request it names; a cancelled request may still have run. An unchanged message travels as its original text; one a handler changed is written anew, where a decimal loses the digits a double does not hold. A request without a response answers -32603 with data naming the `reason`, the HTTP `status` and `ran`.

  Neither namespace sends the `Mcp-Param-*` headers, so a server of revision 2026-07-28 refuses a call of a tool with annotated parameters with -32020. Neither opens the GET stream of a legacy session, so list changes a server sends outside a request are not seen. A request of the server is not relayed: `ping` is answered and any other gets -32601. A replayed session has lost its log level and its resource subscriptions.

- `briko.mcp.sse` reads the `message` events of a `text/event-stream` body from its lines, each event's data within `:max-event-bytes`.

- `briko.mcp.cancel` is the cancellation token a request runs under: cancelled by `cancel!` with the first reason kept, by its deadline, or by its parent. A handler reads `briko.mcp/cancelled?` between steps; `briko.mcp/notify!` and `briko.mcp/progress!` (which sends `notifications/progress` for the request's `progressToken`, refusing a progress that does not increase) stop sending once it is cancelled.
- `briko.mcp.inflight` is the bounded registry of running requests the transports share (`:max-requests`, `:deadline-ms`), each keyed `[scope id]` by its session, by nil for a stdio connection, or by a `private-scope` no notification can name; `feature` handles `notifications/cancelled` by cancelling the request it names on the session it arrived on, ignoring an unknown one. `start!` runs a request and its `:on-outcome` on threads of their own with the dynamic bindings of the caller, as `future` does.
- `briko.mcp.session` is the bounded registry of legacy sessions (`:max-sessions`, least recently used ended first, kept in a `briko.lru` cache) where features keep per-session state.
- `briko.mcp.subscriptions` sends the notifications nobody asked for in the same request. A `hub` names what it announces (`:lists` among tools, prompts and resources, `:subscribe` for resources) and `feature` advertises exactly that. A modern client opens a stream with `subscriptions/listen`, acknowledged with the subset the hub honours, with every message carrying the subscription id; a legacy client subscribes with `resources/subscribe` in its session and receives notifications on its session's channel (stdout, or the SSE stream of an HTTP GET). `resource-updated!` and `list-changed!` queue the notifications, `close!` ends every stream gracefully, and a subscriber whose bounded queue overflows is ended so its client lists again.

```clojure
(require '[briko.mcp.subscriptions :as subs])

(def hub (subs/hub {:lists #{"tools"} :subscribe true :sessions sessions}))
(def server (mcp/server {:server-info {:name "demo" :version "1"}
                         :features [(subs/feature hub) (inflight/feature registry) (mcp/tools tools)]}))
(stdio/serve server {:inflight registry :sessions sessions :subscriptions hub})
(subs/resource-updated! hub "file:///project/config.json")
```

- `briko.mcp.logging` builds the logging feature: a modern request names its level in `_meta` (`io.modelcontextprotocol/logLevel`), a legacy client sets it with `logging/setLevel` for its session, and `log!` sends `notifications/message` at or above that level through a token-bucket `limiter`.

```clojure
(require '[briko.mcp.inflight :as inflight] '[briko.mcp.logging :as logging] '[briko.mcp.session :as session])

(def registry (inflight/registry {:max-requests 32 :deadline-ms 60000}))
(def sessions (session/registry {:max-sessions 16}))
(def server (mcp/server {:server-info {:name "demo" :version "1"}
                         :features [(inflight/feature registry)
                                    (logging/feature {:sessions sessions :limiter (logging/limiter)})
                                    (mcp/tools [{:name "slow" :inputSchema {:type "object"}
                                                 :call (fn [_ request]
                                                         (mcp/progress! request 1 {:total 2})
                                                         (logging/log! request "info" "halfway")
                                                         {:text (if (mcp/cancelled? request) "stopped" "done")})}])]}))
```

- `briko.skill-catalog` builds the catalog an MCP server serves through the Skills extension from each skill's files (a map of relative path to bytes the caller loads), and serves it as a `briko.mcp` feature: `skills/list` and `skills/get` with each manifest signed by the caller's function and the last 64 signatures remembered, `resources/list` and `resources/read` for clients without the extension. A read is an exact lookup in memory, and an unknown URI answers -32602 naming it. A skill is refused with a stable `:code` when its name or a path is outside the manifest grammar, its SKILL.md is missing or not UTF-8, the frontmatter names another skill or no description, or it exceeds the caller's limits. The frontmatter is read in a strict YAML subset: plain one-line `key: value` scalars in file order, refusing quotes, indicators, comments, padding, control characters, duplicate keys and values YAML would read as another type (`true`, `1.5`, `2026-11-28`).

```clojure
(require '[briko.skill-catalog :as catalog])

(def skills (catalog/catalog {"demo" {"SKILL.md" skill-md-bytes "references/a.md" a-bytes}}
                             {:max-files 256 :max-file-bytes 100000 :max-skill-bytes 400000}))
(catalog/frontmatter "---\nname: demo\ndescription: Does a thing.\n---\n")
;; => [["name" "demo"] ["description" "Does a thing."]]
(mcp/server {:server-info {:name "demo"} :features [(catalog/feature skills {:sign sign-entry})]})
```

- `briko.skill-catalog.tree` reads those files from a repository's `skills/` tree, one directory per skill holding a SKILL.md, or stages the tree onto a class directory with an `index.edn` for a jar or a native image, which cannot list resources. Every listing refuses a symbolic link anywhere (a skill directory or the skills directory itself included), anything that is neither a regular file nor a directory, and a name or path outside the manifest grammar of `briko.skill-manifest`, and bounds the entries, depth and skills it walks and the bytes of each file and of the index. `read-index` checks a staged index again before anything it names is read. The namespace loads neither `briko.mcp` nor JSON, so a build script can require it.

```clojure
(require '[briko.skill-catalog.tree :as tree])

;; at build time
(tree/stage! "skills" "target/classes" "demo-skills")
;; at run time
(let [read-resource (tree/classpath-reader)]
  (some-> (tree/read-staged-index "demo-skills" read-resource)
          (tree/read-staged "demo-skills" read-resource)
          (catalog/catalog limits)))
;; in a checkout
(catalog/catalog (tree/read-tree "skills") limits)
```

- `briko.lru` is a bounded map that forgets the least recently used key first, safe to share between threads, so a cache keyed by client input stays bounded. `lookup` returns `[value]` or nil, so a cached nil is a hit. Entries can expire by age (`:ttl-ms`, counted from the store or, with `:ttl-from :access`, from the last use), on the monotonic reading of a `briko.clock/Clock` (`:clock`), so tests advance a `briko.clock.fake` clock instead of sleeping; a full cache drops expired entries before live ones, and `:on-evict` hears of every entry the cache drops by itself. `through` loads a missing key once while any number of threads ask for it: they wait for the one loader and share its value or its exception. Its `:keep?` predicate decides whether a value is stored (a failed read reaches the waiting threads and is then forgotten), and its `:ttl-ms` may be a function of the value. `put-new!`, `update!`, `remove!` and `snapshot` complete the map operations; `briko.mcp.session` keeps its sessions in one.

```clojure
(require '[briko.lru :as lru])

(def c (lru/cache 64 {:ttl-ms 60000}))
(lru/through c k #(expensive k) {:keep? :ok?})
```

- `briko.utf8` decodes bytes as UTF-8 strictly: `decode` returns nil for malformed input instead of replacing it. `encoded-length` counts the bytes a string takes in UTF-8 without encoding it on the JVM, and answers -1 for a string holding a surrogate standing alone, which no UTF-8 can carry; briko's `:max-bytes` limits measure with it.

```clojure
(require '[briko.utf8 :as utf8])

(utf8/decode (byte-array [0x61 -1]))  ;; => nil
(utf8/encoded-length "Größe")         ;; => 7
```

- `briko.skill-manifest` encodes, signs and verifies the `skill-manifest-v1` manifest of an agent skill served through the MCP Skills extension. A manifest names one skill, lists its SKILL.md, and holds only `skill://` URIs without `.` or `..` segments. The signature namespace and the size limits are arguments of every call. A `:malformed` verdict carries a stable `:code` from `malformed-codes` beside its human-readable `:reason`, so a caller branches on the code.

```clojure
(require '[briko.skill-manifest :as sm])

(def limits {:max-files 512 :max-file-bytes 100000 :max-skill-bytes 400000})
(def marker (sm/sign entry {:key-file "/path/to/key" :actor "alice" :namespace "demo-skill-manifest" :limits limits}))
(sm/verify allowed-signers-text (assoc entry :_meta {sm/meta-key marker})
           {:namespaces #{"demo-skill-manifest"} :limits limits})
;; => {:verdict :verified :actor "alice" :namespace "demo-skill-manifest"}
(sm/verify allowed-signers-text (assoc-in entry [:_meta sm/meta-key "format"] "v2")
           {:namespaces #{"demo-skill-manifest"} :limits limits})
;; => {:verdict :malformed :code :unknown-format :reason "unknown manifest format \"v2\""}
```

- `briko.version` orders version strings as tools, registries and forges write them: digit runs by value, words case-insensitively, and a pre-release word (`alpha`, `beta`, `rc`, `dev`, ...) before the release it precedes, so `1.9 < 1.10`, `2025.12 < 2026.9` and `1.0.0-rc1 < 1.0.0 < 1.0.0.1`. `compare` is a total order, so sorting and sorted collections behave; `comparator` takes other pre-release words and bounds. Digit runs are compared by their digits, so no component overflows, and a version longer than 256 characters is refused. `older?` and `at-least?` read a comparison, `numeric` reads the first dotted number of a tool's version line as longs (nil when there is none or it does not fit), and `next-version` steps the last number for an exclusive upper bound.

```clojure
(require '[briko.version :as version])

(sort version/compare ["1.10" "1.0" "1.0-rc1" "1.9"])  ;; => ("1.0-rc1" "1.0" "1.9" "1.10")
(version/numeric "Client Version: v1.29.3")           ;; => [1 29 3]
(version/next-version "1.09")                          ;; => "1.10"
```

- `briko.paths` names where a program keeps its files: the XDG base directories, ignoring a variable that is empty, blank or relative as the specification asks; the home directory (`$HOME` when absolute, else the `user.home` property, else a refusal); `expand-home` for `~` and `~/…`; `abbreviate-home`, its inverse for display, which writes the home directory as `~` on a path boundary only; and `load-edn-config`, which reads one map through `briko.edn` and merges it over defaults. An empty or comment-only file and a dangling symbolic link are refused unless the caller opts in with `:empty :defaults` or `:dangling :missing`.

```clojure
(require '[briko.paths :as paths])

(paths/config-home)                      ;; => "/home/me/.config"
(paths/load-edn-config (str (paths/config-home) "/tool/config.edn")
                       {:store "~/.local/share/tool" :keep 3}
                       {:home-paths [[:store]] :edn {:max-bytes 65536}})
;; an empty file reads as the defaults only when asked for
(paths/load-edn-config path {:keep 3} {:empty :defaults :dangling :missing})
```

  `find-up` answers the first truthy `(pred dir)` from a start directory upward. It never passes a ceiling (the home directory by default, matched also under another spelling such as `/home` for `/var/home`; `:ceiling :root` lifts it) and stops at the first directory, reached through any links, that the current user does not own or that its group or others may write, so a file planted in `/tmp`, in `/` or in a shared checkout above the start cannot speak for it. `files-named` is the predicate for marker files: it answers `{:dir :files :refused}`, listing files another user owns or others may write under `:refused` with the reason.

```clojure
(paths/find-up "." (paths/files-named [".tool.edn" ".tool.local.edn"]))
;; => {:dir "/home/me/project" :files ["/home/me/project/.tool.edn"] :refused []}
```

- `briko.fs` writes files safely. `atomic-write!` stages the content in a uniquely named file beside the target, forces it to disk and renames it into place, so a reader sees the old content or the new and two writers never mix; it refuses rather than falls back when the file system cannot rename atomically. `:mode` gives the staged file exact permissions (`"rwxr-xr-x"`, or `:keep` for those of the file it replaces) before the rename, so the path never shows the umask's mode. Permissions the umask removed are added back through the open file's `/proc/self/fd` entry; without `/proc` (macOS) the file is staged in a directory no other user can change, beside the target or the nearest one above it, given its mode there by name and renamed into place, so no planted link can redirect the chmod. Only where every directory on the way is open to other users is the write refused, unless `:on-narrowed` is given: then the file keeps the narrower mode the umask allowed and the function is told `{:file :requested :granted}` once it is in place. `briko.tar/unpack!` and `briko.zip/unpack!` take `:on-narrowed` too. `:symlink :follow` writes the file a symbolic link at the path ends at, within 40 links and optionally inside a `:root`, instead of replacing the link. `replace-symlink!` repoints a symbolic link in one rename, so readers never find the path missing, and refuses a directory and, unless asked, a regular file. `staged?` recognises the names both stage under. `write-private!` and `create-private-directory!` create a file `rw-------` or a directory `rwx------` in the same call that creates it, refuse whatever already exists at the path, a symbolic link included, and refuse a file system that cannot keep the permissions. `atomic-create!` creates a file exactly once: staged `rw-------` beside the path, forced to disk and hard-linked into place, so it appears whole or not at all and anything already at the path, a racing writer's file included, is refused with `:briko.fs/exists` rather than replaced; a file system without hard links is refused. `relative-parts` and `relative-path` check a name from untrusted input before it is joined to a root (no absolute path, no `..`, no NUL), `link-within?` whether a symbolic link an unpacker places at a relative path, with a given target, stays below the root (`briko.tar` and `briko.zip` both ask it), and `resolve-within` and `create-parents-within!` refuse a write below a root that would pass through a symbolic link or a file on the way. `attributes` reads the type, owner and permissions of a path without following a link, and `ownership-problem` says why a path cannot be trusted to hold only what the current user put there (`:missing`, `:symlink`, `:wrong-type`, `:foreign-owner`, `:group-writable`, `:world-writable`), both through the `Inspect` protocol given as `:inspect`. `ensure-private-directory!` creates a directory `rwx------` or accepts an existing real directory of the current user that is exactly that, refusing a link, another user's directory and, unless `:existing :narrow` narrows it through an open descriptor, a wider mode. `delete-tree!` removes a tree without following any symbolic link in it, on its own stack. `write-if-changed!` writes as `atomic-write!` does unless the file already holds exactly the content with the permissions asked for, and says whether it wrote. `with-private-temp-dir` calls a function with a fresh directory `rwx------` and removes it when the function returns or throws, or when the JVM exits while it runs; `private-temp-dir!` makes one that lives until the JVM exits. Both remove it through `briko.exit`. Every writing step (write, force, link, rename, delete) goes through the `FileOps` protocol given as `:ops`.

```clojure
(require '[briko.fs :as bfs])

(bfs/atomic-write! "state/inventory.edn" (pr-str inventory))
(bfs/atomic-write! "cache/index" bytes {:fsync? false})
(bfs/write-private! (str dir "/token") token)
(bfs/atomic-write! "bin/run" script {:mode "rwxr-xr-x"})
(bfs/atomic-write! "~/.config/app/session" text {:symlink :follow :root home})
(bfs/replace-symlink! "store/app/current" "1.2.3")
(bfs/atomic-create! (str table "/" pseudonym) row)   ; throws :briko.fs/exists the second time
(bfs/create-parents-within! dest "lib/node/index.js") ; => absolute path, no symbolic link on the way
(bfs/ensure-private-directory! (str (paths/state-home) "/tool") {:existing :narrow})
(bfs/ownership-problem "/tmp")                         ; => :foreign-owner
(bfs/delete-tree! unpacked)                            ; a link inside is removed, its target kept
(bfs/write-if-changed! "state/index.edn" text)          ; => false when it already holds text
(bfs/with-private-temp-dir (fn [dir] (sign-with (str dir "/key"))))
(bfs/private-temp-dir! {:dir (paths/runtime-dir) :prefix "tool."}) ; removed when the JVM exits
```

- `briko.exit` runs cleanups when the JVM exits, through one shutdown hook per registry, so libraries that each clean up on exit share a single hook. `register!` returns a handle that `unregister!` takes back; on `System/exit`, the end of the last non-daemon thread, SIGTERM, SIGINT or SIGHUP the hook runs every cleanup still registered, the latest first, each on its own so one that throws keeps none of the others from running. `call-with-cleanup` runs a function with a cleanup that runs exactly once: when the function returns or throws, or on exit while it runs. Nothing runs on SIGKILL, `Runtime/halt` or a crash. `briko.exit.fake/hooks` records the hook a `registry` would install, and `exit!` runs it as the JVM would, without exiting. `briko.process` and `briko.ssh-sign` register their own cleanups here.

```clojure
(require '[briko.exit :as exit])

(def h (exit/register! #(stop! server) {:name "stop the server"}))
(exit/unregister! h)                                     ; => true, it had not run
(exit/call-with-cleanup #(delete! lock) (fn [] (work)))
```

- `briko.fs.fake` scripts the steps of a `briko.fs` write for tests: each step runs for real after a script that may throw to fail it or change the file system to stage a race, and every step is recorded. `inspect` answers `briko.fs/Inspect` from a map for the paths a test names, such as a directory another user owns (`owned-by-other`), and reads every other path for real.

```clojure
(require '[briko.fs.fake :as fake])

(bfs/atomic-write! path "x" {:ops (fake/failing :move 1)}) ; throws :briko.fs/failed, path untouched
(let [ops (fake/scripted (fn [step args n] nil))]
  (bfs/atomic-create! path "x" {:ops ops})
  (map first (fake/steps ops)))                            ; => (:write :force :link :force-directory)
```

- `briko.trust` is an allow list in the style of direnv, for a file that makes a program run code or change its environment, such as a project file a shell hook reads. A decision covers a subject file and the files it pulls in; it is keyed on the subject's real path and holds a SHA-256 `fingerprint` of every file's real path and content (or absence), each framed by its length. `status` answers `:allowed`, `:denied`, `:changed` (a file was edited, added or removed since the decision) or `:unknown`; `allowed?` is true for `:allowed` only. `allow!` and `deny!` decide about the content as it is now and `revoke!` forgets. Files are read within 1 MiB each and 256 per decision, and anything but a regular file is refused. `file-store` keeps one EDN entry per subject, written atomically and `rw-------` in a directory created `rwx------` (`default-dir` puts it under `XDG_STATE_HOME/<app>/trust`), and refuses with `:briko.trust/untrusted-store` a directory or entry another user owns, others may write or that is a link. A malformed entry reads as no decision. `briko.trust.fake/store` keeps decisions in memory for tests.

```clojure
(require '[briko.trust :as trust])

(let [store (trust/file-store (trust/default-dir "tool"))
      files [project-file local-file]]
  (trust/status store files)   ;; => :unknown
  (trust/allow! store files)
  (trust/allowed? store files)) ;; => true, until either file changes
```

- `briko.tar` reads tar archives that may come from anywhere, plain or gzip-compressed (detected by magic): ustar, GNU long names and sparse files, and pax headers. `reduce-entries` and `entries` give the members as data over an InputStream or bytes, without touching a file system; `unpack!` writes them below an existing directory through `briko.fs`, so no member is written through a symbolic link or a file on its way. A name that is not valid UTF-8, is absolute or holds `..` or NUL, a symbolic link that could resolve outside the root (absolute, or with a `..` after another component or above the root), a hard link to anything but a file the archive holds before it, devices, FIFOs and unknown entry types are refused, as is every type left out of `:types`. Caps hold by default and are checked from the headers before data is read: 20000 headers, 64 MiB in total, a hard link counted at the size of the file it copies, 16 MiB per entry and 4096-byte names (`defaults`); `:max-ratio` adds a cap on the ratio of a gzip archive's bytes to its compressed bytes, off by default. Every header checksum and a gzip stream's own checksum are verified, and an archive without its end-of-archive marker is refused as truncated. Permissions keep the rwx bits with the owner always able to read and write; owner, times, setuid, setgid and sticky bits are not restored.

```clojure
(require '[briko.tar :as tar])

(tar/unpack! "node.tar.gz" scratch {:strip 1 :max-bytes (* 1024 1024 1024)}) ; => {:entries 5123 :bytes 98304512}
(tar/unpack! "bundle.tgz" dir {:types #{:file :dir}})                         ; links refused
(map :path (tar/entries archive-bytes))
```

- `briko.zip` reads zip archives that may come from anywhere and unpacks them with `briko.tar`'s caps and refusal style. Everything comes from the central directory, located from the end (ZIP64 and prepended data included); each local header must agree with it, and entries whose data overlaps another's are refused, so one compressed byte is never unpacked twice. The whole directory is checked before any entry is handed out: caps (20000 entries, 64 MiB in total, 16 MiB per entry, 4096-byte names and a ratio of 100 above 1 MiB per entry), names (valid UTF-8, no absolute path, `..`, NUL or backslash), two entries at one path and a file or link where a directory is needed. A zero-length entry whose name ends in `/` is a directory whatever its Unix mode says, as unzip reads the top directory goxz records with a file's mode; one holding data is refused. A symbolic link unpacks when `:types` allows it, as it does by default in both namespaces, and only when its target resolves inside the root by `briko.fs/link-within?`, the check `briko.tar` applies; every target is read and checked before the first entry is handed out, and no entry unpacks through a link of the archive. Devices, FIFOs, sockets, encryption and methods other than stored and deflate are refused. An entry's data is decoded within its declared size and checked against its CRC-32. `unpack!` writes through `briko.fs` as `briko.tar` does, every chunk of a file through the `FileOps` given as `:ops`; `:strip` drops leading components and `:skip-prefixes` leaves out entries such as `"__MACOSX/"`. Unix permissions come from the central directory, with the owner always able to read and write. The limit keys and `:types` are those of `briko.tar`, with the same defaults, which takes `:max-ratio` too, so one limits map serves both. A caller that raises `:max-ratio` or turns it off keeps the absolute caps as its bound: an entry decodes to at most the size it declares, which `:max-entry-bytes` and `:max-bytes` cap before any data is read.

```clojure
(require '[briko.zip :as zip])

(zip/unpack! "tool.zip" scratch {:strip 1 :skip-prefixes ["__MACOSX/"]}) ; => {:entries 12 :bytes 320030}
(map :path (zip/entries archive-bytes {:max-entries 100}))
```

- `briko.compress` decodes gzip (one member or several), zlib (HTTP's `deflate`) and raw deflate within a cap on the decoded bytes (64 MiB) and on the ratio of decoded to compressed bytes (100, once more than 1 MiB was decoded); either cap may be turned off with nil by a caller that bounds the output itself. `decoding-input` decodes a stream as it is read, `decode-bytes` a byte array, and `decode-file!` a file into another written whole through `briko.fs/atomic-write!`, so a refused bomb leaves no partial file. `bounded-input` caps any stream by the bytes read through it. A failure of the source stream passes through unchanged, so a broken connection is not mistaken for data that does not decode; `briko.http`, `briko.tar` and `briko.zip` decode through it.

```clojure
(require '[briko.compress :as compress])

(compress/decode-bytes gzipped :gzip {:max-bytes (* 32 1024 1024)})
(compress/decode-file! "tool.gz" "bin/tool" :gzip)
(compress/decoding-input (compress/bounded-input body 65536) :zlib {:max-ratio nil})
```

- `briko.digest` computes SHA-256 and SHA-512 of bytes, text (UTF-8), streams and files, the last two in bounded memory, and prints digests as lowercase hex without a prefix; a format that writes `sha256-` or `sha256:` adds its own. `checksum-hex`, `checksum-hex-stream` and `checksum-hex-file` take `:md5`, `:sha1`, `:sha256` or `:sha512` for comparing a download with the checksum its publisher printed; MD5 and SHA-1 are offered only there. `sha256-framed`, `sha512-framed` and their hex forms digest a list of parts (strings, byte arrays, `{:file path}` streamed), each behind its length in bytes, so `["a" "bc"]` and `["ab" "c"]` never digest alike; `{:length-bytes 4}` gives the 4-byte frames kajero's Merkle tree uses, 8 bytes is the default. `hmac-sha256` and `hmac-sha256-hex` authenticate a message under a shared key (RFC 2104) and refuse an empty key; `hmac-sha256-matches?` checks a hex signature such as a webhook's, false for anything malformed; `constant-time=` compares two secrets as SHA-256 digests, so the time taken tells neither where they differ nor their lengths.

```clojure
(require '[briko.digest :as digest])

(digest/sha256-hex "abc")              ;; => "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
(str "sha256-" (digest/sha256-hex-file "archive.tar.gz"))
(= published-md5 (digest/checksum-hex-file :md5 "archive.tar.gz"))
(digest/sha256-hex-framed ["present" ".breto.edn" {:file ".breto.edn"}])
```

- `briko.inventory` reads and writes the repository inventory aro writes and krei reads: one EDN map from source id to records, sources sorted by id and records by path, one record per line, below a header of comment lines that survives a rewrite. Reading goes through `briko.edn` within 8 MiB, with no tagged literal, and refuses a record whose keys or values do not fit `record-keys`, or a source that lists one repository twice. `write!` replaces the file through `briko.fs/atomic-write!` only when its text changed; `default-path` is `aro/inventory.edn` in the XDG state home.

```clojure
(require '[briko.inventory :as inventory])

(def inv (inventory/read-file (inventory/default-path) {:missing :empty}))
(inventory/id (first (get-in inv [:sources "metio"])))   ;; => "github.com:metio/aro"
(inventory/write! (inventory/default-path) (assoc-in inv [:sources "metio"] records))  ;; => true when changed
```

- `briko.coordinates` finds the git coordinates of a deps.edn or bb.edn that do not pin both a tag and a full commit id: in `:deps`, in the dependency maps of every alias and in the `:extra-deps` of every bb task. `problems` checks a parsed config and `file-problems` a file; each answers a vector of `{:path :lib :kind :coordinate}`, empty when the config complies, with the kinds `:missing-sha`, `:partial-sha`, `:missing-tag` and `:not-a-coordinate`. `:allow` names the libs that have no tag, each with its reason; their sha must still be full. The check is offline and covers the form only, since tools.deps compares the tag with the sha when it resolves them. The file is read through `briko.edn`, so one that cannot be read as EDN is refused, never passed: a bb.edn whose tasks hold regex or function literals is refused with `:briko.edn/malformed`.

```clojure
(require '[briko.coordinates :as coordinates])

(coordinates/file-problems "deps.edn" {:allow {'io.example/fork "untagged fork of io.example/lib"}})
;; => [{:path [:deps io.github.metio/tik] :lib io.github.metio/tik :kind :missing-tag
;;      :coordinate {:git/sha "063a0711706576c4f1619bda1f6d54612f8a65f3"} :file "deps.edn"}]
```

- `briko.http` makes one HTTP request on `java.net.http` and answers `{:status :headers :body :url}` within a connect deadline (10 s) and a total deadline (60 s) that also covers the body and every redirect, with the body read into memory up to a limit (16 MiB) and refused, never cut short, beyond it. It requires https except to a loopback host as `briko.net/loopback-host?` judges it, follows no redirect unless `:max-redirects` is positive, never follows one from https to http, and drops `Authorization`, `Proxy-Authorization` and `Cookie` when a redirect leaves the origin. Header names must be HTTP tokens and values free of control characters. With `:public-only? true`, for a service that fetches URLs its callers name, every hop must be https and each origin's host is resolved once through `briko.net/resolve-public`; a host with any address that is not public is refused with `:briko.http/address-refused`, and the connection goes to the checked address through the `:connect-to` tunnel, so a resolver that answers otherwise a moment later (DNS rebinding) cannot move it. A redirect to another origin is checked and pinned anew. Every status is an answer; a refusal names the URL without its query and never carries a header value or the body. `trust-context` builds an `SSLContext` trusting only the certificates given, for a private authority.

`:as {:file path}` streams a 2xx body into a staged file beside `path` and renames it over `path` once it is complete, within `:max-bytes` (which may then exceed 2 GiB) and the deadline, forced to disk first; a body over the limit, past the deadline or cut off removes the staged file and leaves `path` untouched, and another status returns a nil `:body` without writing. A HEAD answer is not held to `:max-bytes` by its stated Content-Length. `:connect-to {:host :port}` sends an https request to another address, such as a forwarded port, through a loopback CONNECT tunnel that lives for the one request, while SNI, the Host header and certificate verification use the URL's host; a redirect leaving the origin is then refused.

`:as :lines` reads a 2xx body as UTF-8 lines while it arrives, ending at `\n` or `\r\n`, and hands each to `:on-line` on the reading thread, or collects them as `:body` without one; the answer carries `:lines-read`. A line over `:max-line-bytes` (1 MiB) is refused, or cut at a character boundary with `{:on-long-line :truncate}`; `:max-bytes` bounds the whole stream, and `:max-lines` ends it early with `{:truncated :max-lines}`. A stream still open when `:timeout-ms` ends answers with the lines read so far and `{:truncated :deadline}` instead of a refusal, the incomplete line dropped; this holds only for `:as :lines`. `:on-line` is not called after `request` returns, and a throwing `:on-line` stops the request with `::on-line-failed`, its exception left out because it may quote the line. Another status returns its body as text. `:idle-timeout-ms`, in every body mode, refuses with `::idle-timeout` a hop whose headers or next body bytes do not arrive within it, removing a staged file, so a long download can carry a generous total deadline without a stalled connection holding it.

```clojure
(require '[briko.http :as http])

(http/request :get "https://api.github.com/repos/metio/briko"
              {:headers {"Authorization" (str "Bearer " token)} :as :text :timeout-ms 20000})
;; => {:status 200 :headers {"content-type" ["application/json; charset=utf-8"] ...} :body "{...}" :url "..."}
(http/request :post "http://127.0.0.1:9090/api/v1/admin/tsdb/delete_series" {:query {"match[]" selector}})
(http/request :get url {:max-redirects 3 :allow-redirect? allowed? :max-bytes 1048576})
(http/request :get release-url {:as {:file "/tmp/tool.tar.gz" :on-progress (fn [n total] ...)}
                                :max-bytes (* 4 1024 1024 1024) :max-redirects 5 :timeout-ms 600000})
;; => {:status 200 :headers {...} :body "/tmp/tool.tar.gz" :url "..."}
(http/request :get "https://github.com/api/v3/user" {:connect-to {:host "127.0.0.1" :port 8443}})
(http/request :get watch-url {:as :lines :on-line handle-event :max-lines 20000 :timeout-ms 15000})
;; => {:status 200 :headers {...} :body nil :url "..." :lines-read 412 :truncated :deadline}
(http/request :get release-url {:as {:file dest} :timeout-ms (* 4 60 60 1000) :idle-timeout-ms 60000})
```

`:on-response` is a function called with the status, headers and URL of the final answer before any of its body is read, in every body mode. It returns nil, or `{:max-bytes n}` to lower the limit for this body, so a caller that admits a long stream can hold an error answer to a small one. A function that throws refuses the request with `::on-response-failed`. `{:on-malformed :refuse}`, with `:as :lines`, refuses a line that is not valid UTF-8 with `::malformed-line` instead of replacing its malformed bytes.

`:decompress? true` asks for gzip and deflate and decodes such a body as it is read, in every body mode, with `:max-bytes` bounding the decoded and the received bytes alike; another encoding or a body that does not decode is refused with `::bad-encoding`, and a decoded answer drops `Content-Encoding` and `Content-Length`. `redacted-url` gives the scheme, host, port and path of a URL, as refusals name it.

`:transport` names the `briko.http/Transport` that carries the request, `jdk-transport` when nil. `:clock` names the `briko.clock/Clock` the deadline and the idle timeout are measured on, the system clock when nil; a request refuses for want of time only once none is left, never with part of a millisecond to go. Every check and limit above applies before and after any transport: a transport only connects, sends one hop and hands back the status, the headers and an unread body stream.

- `briko.http.fake` is a scripted `briko.http/Transport` for tests. Rules pair a matcher (`[method url]` with the URL exact or a predicate, or a predicate of the hop) with a response (a partial `{:status :headers :body}` map, or a function of the hop); the first match answers, and a hop no rule matches is refused with `:briko.http.fake/unscripted`. `timed-out`, `connect-failed`, `connect-timeout` and `tls-failed` script failed hops; `partial-body` delivers bytes and then fails, `stalled-body` delivers bytes and then waits until the request's own deadline cuts it off, `sized-body` generates a large body, and `in-turn` answers a sequence. briko.http checks the request before the fake sees it and reads the scripted body under the same limits, so a request the real transport refuses is refused here too. `calls` returns every hop with its method, URL, headers and body.

```clojure
(require '[briko.http.fake :as fake])

(let [transport (fake/transport [[[:get "https://api.example.org/items"] {:body "[]"}]
                                 [[:get "https://api.example.org/slow"] (fake/timed-out)]])]
  (http/request :get "https://api.example.org/items" {:transport transport :as :text})
  ;; => {:status 200 :headers {} :body "[]" :url "https://api.example.org/items"}
  (http/request :get "http://api.example.org/items" {:transport transport})
  ;; refused with :briko.http/insecure-url; the fake saw nothing
  (map :url (fake/calls transport)))
;; => ("https://api.example.org/items")
```

- `briko.http.server` holds what an HTTP server adds to its responses and reads from its requests, over plain maps any server hands over. `security-headers` are `X-Content-Type-Options: nosniff`, a default-deny `Content-Security-Policy` with `frame-ancestors 'none'` (a page names its own with `:csp`, which must keep `frame-ancestors`) and `Referrer-Policy: no-referrer`; `with-security-headers` adds them to a response and `wrap-security-headers` to every response of a handler, never over a header the response names itself in any case. `parse-query` reads a query string or form body into a map from each name to the vector of its values, refusing more than 1000 pairs or 65536 characters with `:briko.http.server/too-large` and a malformed escape or bytes that are not UTF-8 with `:briko.http.server/malformed`.

```clojure
(require '[briko.http.server :as server])

(def handler (server/wrap-security-headers page-handler))
(server/parse-query "bundle=https%3A%2F%2Fexample.org%2Fb.tgz&a=1&a=2")
;; => {"bundle" ["https://example.org/b.tgz"] "a" ["1" "2"]}
```

- `briko.http.fake-server` is a scripted HTTP server on a loopback address for tests that need real sockets: deadlines, stalls, drips, resets, TLS and what a client actually sends. Written on plain sockets, it runs under babashka. A script maps each request (`{:method :path :query :headers :body :body-bytes}`, plus `:sni` over TLS) to a response: a whole body, `:chunks` written `:pause-ms` apart (framed with `:chunked? true`), `:hold-ms` to keep the connection open, `:silent? true` to never answer, `:reset? true` to end with a TCP reset, or `:write` to write the bytes itself. The server binds a loopback address only, reads a request head within 64 KiB and 100 headers and a body within `:max-body-bytes`, and records every request. HTTPS takes the caller's `:ssl-context`; no key ships with briko. `with-server` starts one for a function and stops it afterwards.

```clojure
(require '[briko.http.fake-server :as fake-server])

(fake-server/with-server
  (fn [request] {:status 200 :chunks ["a" "b"] :pause-ms 500})
  (fn [{:keys [url] :as server}]
    (http/request :get url {:timeout-ms 200})   ;; refused with :briko.http/timeout
    (fake-server/requests server)))
```

- `briko.http.json` calls JSON APIs over `briko.http` and `briko.json`. `get-json` answers the parsed body of a 2xx (keys as keywords, nil for an empty body, gzip and deflate asked for and decoded); `get-pages` reads every item of a list, following `Link: <…>; rel="next"` on the first URL's origin only, or counting `:page-param` pages until one is empty or shorter than the first (with `:links :ignore` even when the server sends a Link header, for a forge whose links name an address the client does not reach it at), and refuses a list longer than `:max-pages` (100) instead of cutting it short. Another status is refused as `::auth`, `::not-found`, `::rate-limited`, `::server` or `::client`, with `:status`, the URL without its query and a one-line `:excerpt` of the body of at most 200 code points with hidden code points escaped; a body that is not JSON is `::decode`. 500, 502, 503, 504, 429 and a rate-limited 403 are repeated after each of `:retry-pauses-ms` (2 s and 10 s), or after the longer wait `Retry-After` or `X-RateLimit-Reset` asks for, while that stays within `:max-wait-ms` (60 s); a longer wait is refused at once with `:wait-ms`. Waits and the request deadline go through a `briko.clock/Clock` (`:clock`); `briko.clock.fake/clock` (or `briko.http.fake/clock`) records them without waiting. `rate-wait-ms` reads the wait a response asks for. `post-json` posts a value written by `briko.json` as `application/json` and answers the parsed result with the same classified refusals; it is sent once, and a transient answer is repeated only for a call the caller declares `:idempotent? true`, such as a read-only JSON-RPC method. The `:json` options and the request headers are checked before anything is sent.

```clojure
(require '[briko.http.json :as hjson])

(hjson/get-json "https://api.github.com/repos/metio/briko" {:headers {"Authorization" (str "Bearer " token)}})
;; => {:name "briko" :default_branch "main" ...}
(hjson/get-pages "https://codeberg.org/api/v1/orgs/metio/repos" {:query {"limit" 50} :page-param "page"})
;; => [{:name "..."} ...]
(hjson/get-pages "https://api.github.com/repos/metio/briko/actions/runs" {:items :workflow_runs :query {"per_page" 100}})
```

- `briko.notify` builds the bodies chat and alerting services take for a short message, as pure data: one function each for Slack, Discord, Matrix, Mattermost, Rocket.Chat, Google Chat, Teams, ntfy, Gotify, Pushover, Telegram, Opsgenie, Alertmanager and PagerDuty, and `payload` to pick one by keyword. A message is a string or a vector of strings and `[:code s]`, `[:strong s]` or `[:em s]` segments; `plain` renders its text and `html` escapes every HTML metacharacter, so text from a ticket title or a cluster cannot add markup to Matrix's formatted body. Slack's text escapes `&`, `<` and `>` so it cannot form a link or `<!channel>`, Discord's body allows no mentions, and Matrix's carries an empty `m.mentions`. A message holds at most 65536 characters, and Discord (2000), Telegram (4096) and Matrix text beyond what the service accepts is refused, never cut. `matrix-send-request` builds the `PUT …/_matrix/client/v3/rooms/<room>/send/m.room.message/<txn>` request with both ids percent-encoded, `webhook-request` a JSON POST, and `post!` sends either through `briko.http`, so its rules and its `:transport` seam apply. No refusal carries the message or a token.

```clojure
(require '[briko.notify :as notify])

(def content (notify/matrix [[:code cluster] ": " message " by " actor]))  ;; formatted_body escaped
(notify/post! (notify/matrix-send-request homeserver "!room:example.org" (str (random-uuid)) content {:token token})
              {:timeout-ms 10000})
(notify/post! (notify/webhook-request url (notify/payload :slack text)))
```

- `briko.loopback` guards each request an HTTP server bound to a loopback address answers, against DNS rebinding and cross-origin pages, over a plain request map any server can build (`{:headers {"host" … "origin" …}}`, names in lower case); it starts no server. `guard` answers 421 unless Host names the server exactly (`localhost` or the canonical address it is bound to, with its port; never `127.1`, `0x7f.1`, `2130706433` or `localhost.`), 403 for an Origin other than its own, and 413 or 400 for a Content-Length over the limit or malformed. `bearer-refusal` answers 401 unless the Authorization header presents the token, compared in constant time. `read-token-file` reads a token of at least 32 characters through `briko.secret`, refusing a file its group or others can reach; `read-body` reads at most one byte past the limit. Each refusal is a fixed response map that never echoes the request.

```clojure
(require '[briko.loopback :as loopback])

(def cfg (loopback/config {:host "127.0.0.1" :port 7270 :max-body-bytes 16777216}))
(def token (loopback/read-token-file "/run/credentials/tik.service/mcp-token"))

(or (loopback/guard cfg request)
    (when (= "/mcp" path) (loopback/bearer-refusal token request))
    (if-let [body (loopback/read-body in 16777216)]
      (handle request body)
      (:too-large loopback/refusals)))
```

- `briko.net` decides whether a host names this machine and works with the ports of its loopback interface. `loopback-host?` judges a host by its text alone, never through a resolver: `localhost`, an IPv4 address in 127.0.0.0/8 in dotted decimal without leading zeros, or ::1 in any spelling of its groups, with or without brackets; `localhost.`, `127.1`, `127.000.0.1`, `0x7f.1` and `::ffff:127.0.0.1` are refused. `briko.http` (whether plain http may go to a host) and `briko.loopback` (whether a server address is loopback) both ask it. `free-port` returns a port the kernel chose on a loopback address, `bindable` answers `:free`, `:in-use` (also for a program that binds without accepting) or `:permission-denied`, and `accepts?` connects within `:timeout-ms` (1 s by default). They bind and dial only loopback addresses, never the wildcard, through the `Ports` protocol given as `:ports`; `briko.net.fake/ports` scripts free, listening, held, denied and failing ports for tests and records every call. A free port was free when it was chosen; another program can take it before the caller binds it. `public-address?` tells an address on the public internet from one of this machine, a private or carrier-grade NAT network, link-local, multicast, documentation and other reserved ranges, judging an IPv4-mapped or NAT64 IPv6 address by the IPv4 address it embeds and refusing 6to4, Teredo and IPv4-compatible ones. `resolve-public` resolves a host once through the `Resolver` given as `:resolver` (the system's by default; `briko.net.fake/resolver` scripts one, also one whose answer changes between lookups), within `:timeout-ms`, and refuses it with `:briko.net/not-public` unless every address is public, without naming the address.

```clojure
(require '[briko.net :as net])

(net/loopback-host? "[0:0::1]")                 ;; => true
(net/loopback-host? "127.000.0.1")              ;; => false
(let [port (net/free-port)] (net/bindable port)) ;; => :free
(net/accepts? 8443 {:timeout-ms 200})           ;; => false when nothing listens
```

- `briko.concurrent` runs a function over items, or a collection of thunks, on at most `:parallelism` threads at once (two more than the processors by default, as `pmap`), and returns the results in input order. It starts one worker thread per slot, never one per item, and a bound of one runs in the calling thread. The first failure in input order is rethrown as the function threw it, never wrapped in an `ExecutionException`, once the items in flight have finished, and no item starts after a failure. A caller that wants every item's outcome catches inside the function. An interrupted caller starts no further item, interrupts the workers and throws `InterruptedException`. `within` runs one thunk on a daemon thread of its own, with the caller's bindings, for at most a timeout: it returns the value or rethrows what the thunk threw, unwrapped; at the timeout it interrupts the thread, waits up to `:grace-ms` (100) for it to end, and returns `:on-timeout` (`:briko.concurrent/timed-out`), so given-up work stops instead of running on. An interrupted caller interrupts the thread too.

```clojure
(require '[briko.concurrent :as concurrent])

(concurrent/map-all fetch! repositories {:parallelism 4})          ;; => [result …] in order, or the first failure thrown
(concurrent/map-all #(try {:value (update! %)} (catch Exception e {:failed (ex-message e)})) repositories {:parallelism 4})
(concurrent/values {:pods #(get-pods ctx) :events #(get-events ctx)}) ;; => {:pods … :events …}
(concurrent/within #(run-hook! context) 30000 {:on-timeout :hook-timed-out})
```

- `briko.cli` parses a command line from one spec and renders the help text from the same spec, so the two cannot drift. Each option is declared once: name, single-letter `:aliases`, valued or a switch (`:coerce :boolean`), coercion (`:string`, `:long`, or a function, set or map), `:repeat?`, `:default`, `:desc` and a `:ref` placeholder. `parse` reads options anywhere among the positionals; a valued option takes `--name=value` or the next token unless that token looks like an option, `--no-name` turns a switch off, `--` ends the options and a lone `-` is a positional. With `:commands`, the first positional names the command, and a `:pass-through?` command hands on everything from its first argument unread. Unknown options and commands (offering the spec's nearest names through `briko.text/closest`), a missing value, a value given to a switch, a repeated option and a value its coercion refuses are refused with a stable `:type`; no refusal carries an option value. `help` wraps to the width the caller passes, such as `briko.terminal/width`, counting terminal columns through `briko.text`. Nothing prints or exits.

```clojure
(require '[briko.cli :as cli])

(def spec {:usage "tool [OPTIONS] COMMAND [ARGS]"
           :commands [{:name "fetch" :usage "fetch [SOURCE...]" :desc "Fetch the sources"}
                      {:name "run" :desc "Run a command" :pass-through? true}]
           :options [{:name :config :aliases [:c] :ref "FILE" :desc "The config file"}
                     {:name :jobs :coerce :long :default 4 :desc "Parallel jobs"}
                     {:name :dry-run :coerce :boolean :desc "Change nothing"}]})

(cli/parse ["fetch" "a" "--dry-run" "-c" "x"] spec)
;; => {:command "fetch" :args ["a"] :opts {:dry-run true :config "x" :jobs 4}}
(cli/parse ["run" "--dry-run" "make" "--jobs" "x"] spec)
;; => {:command "run" :args ["make" "--jobs" "x"] :opts {:dry-run true :jobs 4}}
(print (cli/help spec {:width 80}))
```

## Cryptography

briko implements no cryptographic primitive. Hashes and signature checks are the JDK's (`java.security`: SHA-256, SHA-512, Ed25519), and signing is OpenSSH's (`ssh-keygen`), so briko never reads a private key. What briko implements itself is the parsing of the SSHSIG wire format and of allowed-signers lines, and the assembly of the bytes a signature covers. Its tests check those verdicts against `ssh-keygen` on signatures `ssh-keygen` made.

## Development

The toolchain comes from [breto](https://github.com/metio/breto): run `eval "$(breto env)"` in the checkout, then

```shell
bb test        # the test suite on the JVM (kaocha) and under babashka
bb lint        # clj-kondo, failing on warnings
bb analyze     # eastwood and splint
bb fmt         # cljfmt check; `bb fmt fix` rewrites
bb reflection  # load every namespace on the JVM and fail on a reflection warning
reuse lint     # licence headers
```

### Verification harness

`dev/verify` checks claims about briko's functions with [pruvo](https://github.com/metio/pruvo) and the cvc5 SMT solver that `.breto.edn` installs. pruvo evaluates code at run time, which a native image refuses, so the harness lives outside `src`, behind the `:verify` alias and its own bb tasks, and no consumer resolves it.

- Layer C executes the backoff, clock, random, text, loopback, http.json and lru functions and `briko.finder`'s picks from source over every 64-bit input (`briko.verify.numeric`, `briko.verify.finder`).
- Layer B explores the states of `briko.lru` and `briko.mcp.cancel` through their public calls (`briko.verify.lru`, `briko.verify.cancel`).
- Layer A calls `briko.backoff`, `briko.clock` and their fakes, the functions that walk deep data (`briko.json-schema`'s `compile`, `valid?` and `errors`, `briko.text`'s `paint` and `printable-data`) and `briko.notify/webhook-request` with boundary values (`briko.verify.sweep`).

The verdicts are recorded in `dev/verify/rows`, and `dev/verify/mutants.edn` holds one-line edits of `src` that each layer must catch.

```shell
bb verify          # the harness on the JVM (kaocha) and under babashka
bb verify:bb briko.verify.numeric-test
bb verify:record   # record the rows anew after a change meant to change a verdict
bb pruvo recall dev/verify/registry.edn   # pruvo's own recall, after bb verify:record roots
```

The tests skip without cvc5, and fail instead with `PRUVO_REQUIRE_SOLVER=1`, as CI's Harness jobs run them. `BRIKO_VERIFY_SRC=target/verify/mutants/U3-checked-sub bb verify:bb` runs the checks of `src` against a mutant root written by `bb verify:record roots`, and they fail.

## License

[0BSD](LICENSES/0BSD.txt).
