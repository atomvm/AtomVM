<!--
 Copyright 2019-2022 Fred Dushin <fred@dushin.net>

 SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
-->

# AtomVM Documentation

AtomVM documentation is built using the following tools:

* Sphinx, for main HTML, PDF, and ePUB documentation
* Doxygen, for AtomVMLib API documentation
* Rebar3, for Erlang library documentation (requires active internet connection during build to retrieve tool dependancies)
* Graphviz, for image generation

## Unified ExDoc site

Run `elixir doc/gen_unified_docs.exs --strict` from the repository root to
build the application guides and Erlang and Elixir APIs in `doc/unified`.
The default build needs neither Doxygen nor Graphviz. It produces HTML,
Markdown, `AtomVM.epub` and `llms.txt`.

To include the C runtime, install Doxygen and Graphviz and run
`elixir doc/gen_unified_docs.exs --strict --with-c`. This also installs
`doxygen_ex` through Mix. Choose **C Runtime** for
internals, contributor guides and the libAtomVM reference, or **All** to search
both sections. The C sidebar and search index load only when needed.

The full build adds `AtomVM-C-Runtime.epub` and `c-runtime-llms.txt`. The HTML site
links across sections. Each book keeps references to the other book as text.

The unified ExDoc generator uses the unmodified `dist/mermaid.tiny.js` from
[`@mermaid-js/tiny@12.4.1`](https://cdn.jsdelivr.net/npm/@mermaid-js/tiny@12.4.1/dist/mermaid.tiny.js)
and its MIT license in `doc/vendor`. HTML loads the local script when you expand
the first diagram. Drag to pan, use the zoom controls or open the diagram in
fullscreen. Markdown keeps Mermaid fences. EPUB includes static Graphviz SVGs
for struct collaboration diagrams and omits file dependencies. No npm installation
or CDN access is needed to render diagrams.

## CMake targets

Dependencies and make files are generated via the standard CMake tooling used in AtomVM builds.  However, the documentation sets are not built by default.  Instead, issue the following make targets after a CMake

* `make sphinx-html` to build the Sphinx HTML documentation (includes libAtomVM 'C' and Erlang APIs)
* `make sphinx-epub` to build the Sphinx ePUB documentation, (includes Erlang APIs)
* `make doc` to build all of the above


## Sphinx

To build documentation using Sphinx, we recommend using a Python virtual environment.

    shell$ python3 -m venv $HOME/python-env/sphinx
    shell$ . $HOME/python-env/sphinx/bin/activate

    (sphinx) shell$ python3 -m pip install sphinx
    ...
    (sphinx) shell$ python3 -m pip install myst-parser
    ...
    (sphinx) shell$ python3 -m pip install sphinx-rtd-theme
    ...
    (sphinx) shell$ python3 -m pip install gitpython
    ...
    (sphinx) shell$ python3 -m pip install breathe
    ...
    (sphinx) shell$ python3 -m pip install pygments


There is also a reqirements.txt to simplify installing all of the dependencies at once.

    shell$ python3 -m venv $HOME/python-env/sphinx
    shell$ . $HOME/python-env/sphinx/bin/activate

    (sphinx) shell$ python3 -m pip install -r requirements.txt
