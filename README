# SCHEIME

SCHEIME (Scheme from HEI) is an educational Scheme interpreter written in Steel Bank Common Lisp (SBCL).
My goal for SCHEIME was to provide a compact, readable implementation of a Scheme interpreter while learning Common Lisp and the fundamentals of language implementation.

## Features

- Arithmetic
- Comparisons
- Lists
- quote
- if
- define
- lambda
- User-defined procedures
- Recursion
- REPL
- Basic Script execution (.scm)

## Example (example.scm)

```scheme
(define fact (lambda (n) (if (= n 0) 1 (* n (fact (- n 1))))))
(display (fact 5))
```

Output:

```text
120
```

## Building

Source builds require SBCL. Standalone Windows releases do not require SBCL.

Run interactively:

```bash
sbcl --script scheime.lisp
```

Run a script:

```bash
sbcl --script scheime.lisp examples/factorial.scm
```

Build a standalone executable:

```bash
sbcl --script build.lisp
```

## Project Status

**Version:** VHEI 1.0.0

SCHEIME is considered feature-complete for its educational goals. Future work may include additional language features, improved tooling, and self-hosting experiments.

## License

MIT