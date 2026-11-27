(export #t)

(import
  (only-in :std/cli/getopt getopt getopt-parse getopt-display-help flag option call-with-getopt-parse)
  (prefix-in :std/cli/multicall multicall-)
  (only-in :clan/cli getopt-spec/backtrace process-opts/backtrace)
  (only-in :clan/hash hash-removed)
  (only-in :clan/list pair-tree-for-each!)
  (only-in :clan/path-config set-path-config-root!)
  (only-in ./object .has? .@ object?)
  (only-in ./brace @method))

(def (->getopt-spec x)
  (cond
   ((not (object? x)) (multicall-->getopt-spec x))
   ((and (.has? x .type) (.has? (.@ x .type) .getopt-spec)) (->getopt-spec ((.@ x .type .getopt-spec) x)))
   ((.has? x getopt-spec) (->getopt-spec (.@ x getopt-spec)))
   (else (error "No getopt-spec" x))))

(def (call-with-processed-command-line x args function)
  (if (not (object? x))
    (multicall-call-with-processed-command-line x args function)
    (let ((parser (apply getopt (->getopt-spec x)))
          (processors
           (cond
            ((and (.has? x .type) (.has? (.@ x .type) .process-opts)) ((.@ x .type .process-opts) x))
            ((.has? x process-opts) (.@ x process-opts))
            (else (error "No process-opts" x)))))
      (def (process! opts) (pair-tree-for-each! processors (cut <> opts)))
      (call-with-values (lambda () (getopt-parse parser args))
        (case-lambda
          ((opts) (process! opts) (call-with-getopt-parse parser opts function))
          ((path opts) (process! opts) (function (if (symbol? path) [path] path) opts)))))))

(def options/base {getopt-spec: ? [] process-opts: ? []})

(def (make-options getopt-spec_ (process-opts_ []) (super options/base))
  {(:: @ super)
   getopt-spec: => (cut cons <> getopt-spec_)
   process-opts: => (cut cons <> process-opts_)})

(def options/backtrace (make-options getopt-spec/backtrace process-opts/backtrace))

(def options/path-config-root
  (make-options [(option 'path-config-root #f "--path-config-root"
                         help: "Directory under which to configure all runtime paths")]
                [(lambda (opt) (let (root (hash-removed opt 'path-config-root))
                                 (when root (set-path-config-root! root))))]))

(def options/help
  {(:: self [options/base])
   getopt-spec: => (cut list <> (flag 'help "-h" "--help" help: "Show help"))
   process-opts: =>
   (cut list <>
        (lambda (opts)
          (when (hash-get opts 'help)
            (getopt-display-help (apply getopt (->getopt-spec self))
                                 (multicall-current-program-string))
            (force-output)
            (exit 0))))})
