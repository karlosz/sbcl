(in-package :sb-manual)

(defsection @sb-deliver (:title "sb-deliver")
  "The `SB-DELIVER` module turns a program into one executable file
  without the parts of SBCL that the program can't reach. A small
  program takes 16 MB instead of 39 MB, and does the same as before. It
  takes 9 MB if some conveniences are left out as well, and 2 to 5 MB
  if it is compressed.

  This module is experimental. It works on arm64 only, without the
  `:IMMOBILE-SPACE` feature.

  The program is an ASDF system that says which function to start with:

      (defsystem \"my-app\"
        :depends-on (\"cl-ppcre\")
        :build-pathname \"my-app\"
        :entry-point \"my-app:main\"
        :components ((:file \"my-app\")))

  Then these forms make the executable `my-app` in the directory of the
  system:

      (require :sb-deliver)
      (sb-deliver:deliver :my-app)

  Starting from there, more can be left out, and one can check that the
  program still does the same:

      (sb-deliver:deliver :my-app
                          :drop '(:external-formats :character-names)
                          :test '((\"--version\") (\"input.txt\")))"
  (sb-deliver:deliver function)
  "SB-DELIVER:DELIVER compiles and loads the system in the current
  process, but makes the executable in new ones. So what else is loaded
  doesn't get into the program, and the current process goes on."
  (@sb-deliver-parts section)
  (@sb-deliver-programs section)
  (@sb-deliver-problems section))

(defsection @sb-deliver-parts (:title "Parts That Can Be Left Out")
  "Functions, classes and other objects are left out if nothing in the
  program refers to them. Some parts of SBCL need more than that,
  because SBCL itself refers to them, or because a program can get at
  them by name.

  These are kept if the program, including the libraries that it uses,
  calls a function that needs them:

  - `:COMPILER`, for COMPILE, COMPILE-FILE, LOAD or `ASDF:LOAD-SYSTEM`.
    It takes 11 MB.

  - `:EVALUATOR`, for EVAL or LOAD. Without `:COMPILER`, SBCL's
    interpreter evaluates the code (see @INTERPRETER). It can define
    variables, functions, macros and classes, but not structures.

  - `:NAMES`, for INTERN, FIND-SYMBOL, READ, DO-SYMBOLS or EVAL. These
    are the functions, variables and classes of the program that
    nothing refers to except by name.

  - `:CLASS-DEFINITION`, for DEFCLASS, DEFMETHOD and the like in a
    function, and for ADD-METHOD or EVAL. The classes, generic
    functions and methods that the program was loaded with work without
    it.

  These are kept unless they are in the :DROP argument of
  SB-DELIVER:DELIVER:

  - `:DEBUG-INFO`, which backtraces are made of. Without it, an
    unhandled error only prints its message, and some messages say
    less.

  - `:EXTERNAL-FORMATS`. Without it, UTF-8, Latin-1 and ASCII remain.

  - `:CHARACTER-NAMES`. Without it, CHAR-NAME returns `\"UE9\"` for the
    character with the code 233.

  SB-DELIVER:DELIVER reports what it kept and why, and how much the
  parts take that can still be dropped:

      /home/me/server: 22.4 MB (42.7 MB before)
      Kept:
        :EVALUATOR        BORDEAUX-THREADS::BINDING-DEFAULT-SPECIALS calls EVAL
        :NAMES            goes with :EVALUATOR
        :CLASS-DEFINITION goes with :EVALUATOR
      Can be dropped:
        :DEBUG-INFO 4.3 MB, :EXTERNAL-FORMATS 2.7 MB, :CHARACTER-NAMES 1.3 MB

  A call doesn't mean that the program ever gets there. The function in
  this example evaluates the special bindings that are passed for a new
  thread. If the program passes none, it works with
  `:DROP '(:EVALUATOR :NAMES :CLASS-DEFINITION)`.")

(defsection @sb-deliver-programs (:title "Delivered Programs")
  "A delivered program differs from the same code in SBCL as follows:

  - All command line arguments are for the program, even `--version`
    and `--help`. They are in SB-EXT:*POSIX-ARGV*, and without the
    name of the program in `UIOP:*COMMAND-LINE-ARGUMENTS*`.

  - It doesn't enter the debugger. An unhandled error prints its
    message and a backtrace, and the exit code is 1.

  - Without `:COMPILER`, the first calls of generic functions don't
    compile anything. Some kinds of dispatch are slower because of
    that.

  A compressed program has to unpack everything when it starts. A
  small one takes about 0.1 s for that instead of 0.01 s, and two to
  three times the memory. Compression needs an SBCL that was built with the
  `:SB-CORE-COMPRESSION` feature. All programs made with such an SBCL
  need the zstd library where they run, compressed or not.")

(defsection @sb-deliver-problems (:title "When Something Is Missing")
  "A program that calls something that was left out with a part signals
  an error that says so:

      EVAL was called, but this program was delivered without it. Use
      :KEEP '(:EVALUATOR).

  It is also possible that a function or class is missing that the
  program only finds by name, in a way that SB-DELIVER:DELIVER doesn't
  recognize. Then the program signals an error of type
  UNDEFINED-FUNCTION, for example. The :KEEP argument can have the
  symbol, the name of a package, or `:NAMES` for all of them.

  The :TEST argument is the way to find such cases before anyone else
  does. Each element is a list of command line arguments. The program
  is run with them before and after parts are left out, and it is an
  error if it prints something else or has another exit code. The
  executable stays, so that one can look at it.")
