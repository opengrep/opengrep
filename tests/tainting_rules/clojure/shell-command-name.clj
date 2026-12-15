(defn f []
  (let [x (source)]
    (!sh_cmd! "return")
    ;; ruleid: shell-command-name
    (sink x)))
