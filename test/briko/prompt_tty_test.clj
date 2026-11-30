;; SPDX-FileCopyrightText: The briko Authors
;; SPDX-License-Identifier: 0BSD

(ns briko.prompt-tty-test
  "Runs briko.prompt's real console under a pseudo-terminal: a python3
   driver forks bb on a pty, waits for the question and types the answer.
   Without python3 or bb on the PATH, each test prints SKIPPED and passes."
  (:require [babashka.fs :as fs]
            [briko.process :as process]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]))

(def ^:private driver
  "Forks argv on a pseudo-terminal, writes the answer once the question
   mark has been printed, and prints everything the terminal showed, as a
   Python bytes literal, within 30 seconds."
  (str/join
   "\n"
   ["import os, pty, select, sys, time"
    "answer = sys.argv[1].encode()"
    "pid, fd = pty.fork()"
    "if pid == 0:"
    "    os.execvp(sys.argv[2], sys.argv[2:])"
    "out = b''"
    "sent = False"
    "end = time.time() + 30"
    "while time.time() < end:"
    "    ready, _, _ = select.select([fd], [], [], 0.5)"
    "    if not ready:"
    "        continue"
    "    try:"
    "        data = os.read(fd, 4096)"
    "    except OSError:"
    "        break"
    "    if not data:"
    "        break"
    "    out += data"
    "    if not sent and b'?' in out:"
    "        time.sleep(0.2)"
    "        os.write(fd, answer)"
    "        sent = True"
    "os.waitpid(pid, 0)"
    "sys.stdout.write(repr(out))"
    ""]))

(defn- under-pty
  "What the terminal showed while bb evaluated form with answer typed, or
   nil after printing SKIPPED when python3 or bb is missing."
  [test-name form answer]
  (let [python (fs/which "python3")
        bb (fs/which "bb")]
    (if (and python bb)
      (let [dir (fs/create-temp-dir {:prefix "briko-prompt-tty"})
            script (str (fs/path dir "drive.py"))]
        (try
          (spit script driver)
          (let [{:keys [exit out err]}
                (process/run [(str python) "-I" script answer (str bb) "-cp" (str (fs/absolutize "src")) "-e" form]
                             {:timeout-ms 60000})]
            (is (zero? (long exit)) err)
            out)
          (finally
            (fs/delete-tree dir))))
      (println "SKIPPED" test-name "- needs python3 and bb on the PATH"))))

(deftest a-confirmation-is-read-from-the-terminal
  (when-let [shown (under-pty "a-confirmation-is-read-from-the-terminal"
                              "(require 'briko.prompt) (prn [:answer (briko.prompt/confirm? \"Proceed?\")])"
                              "yes\n")]
    (is (str/includes? shown "Proceed? [y/N] yes"))
    (is (str/includes? shown "[:answer true]"))))

(deftest a-secret-is-not-echoed
  (when-let [shown (under-pty "a-secret-is-not-echoed"
                              "(require 'briko.prompt) (prn [:length (count (briko.prompt/ask-secret \"Token?\"))])"
                              "hunter2\n")]
    (is (str/includes? shown "[:length 7]"))
    (is (not (str/includes? shown "hunter2")) "the typed secret never reached the screen")))

(deftest echo-is-back-after-a-secret
  (when-let [shown (under-pty "echo-is-back-after-a-secret"
                              (str "(require 'briko.prompt) (briko.prompt/ask-secret \"Token?\")"
                                   " (prn [:echo (str (:out (briko.process/run [\"stty\" \"-a\"] {:in :tty})))])")
                              "hunter2\n")]
    (is (re-find #"[^-]echo " shown) "stty shows echo on again")))
