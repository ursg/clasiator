Clasiator - Common Lisp bindings and tools for Vlasiator outputs

## Description

Clasiator is a set of tools for loading, processing and analzying Vlasiator output files.
[Vlasiator](https://github.com/fmihpc/vlasiator) is a hybrid-kinetic simulatino code for space plasmas.

Note that the common lisp bindings are very rudimentary at the moment. Much
more bindings in [Python](https://github.com/fmihpc/analysator) and
[Julia](https://github.com/henry2004y/Vlasiator.jl) exist and should be
preferred for production use.

## Installation

Clasiator is distributed as an ASDF. It is most easily installed via Quicklisp:
First, checkout this repository into your quicklisp local-projects directory:

```bash
git clone https://github.com/myproject/clasiator.git ~/quicklisp/local-projects/clasiator
```

Then, load the ASDF file in your lisp environment:

```lisp
(ql:quickload :clasiator)
```

## Documentation and Reference

Are currently nonexistent.
