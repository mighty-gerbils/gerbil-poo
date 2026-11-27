(export cli-test)
(import :std/test (only-in :std/cli/getopt option command argument) ../cli ../brace)

(def cli-test
  (test-suite "clan/poo/cli"
    (test-case "inherited processors see parsed values"
      (def seen [])
      (def base (make-options [(option 'n "-n" "--number" value: string->number)]
                              [(lambda (h) (set! seen (cons (hash-ref h 'n) seen)))]))
      (def opts (make-options [] [(lambda (_) (set! seen (cons 'child seen)))] base))
      (check (call-with-processed-command-line opts ["-n" "7"] (lambda (n: n) n)) => 7)
      (check seen => '(child 7)))
    (test-case "command selections reach the handler"
      (def opts (make-options [(command 'show (argument 'file))]))
      (check (call-with-processed-command-line opts ["show" "a"]
               (lambda (path h) (cons path (hash-ref h 'file))))
             => '((show) . "a")))))
