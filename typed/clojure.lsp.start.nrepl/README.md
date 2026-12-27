<!-- DO NOT EDIT! Instead, edit `dev/resources/root-templates/typed/clojure.lsp.start.nrepl/README.md` and run `./script/regen-selmer.sh` -->
# typed.clojure.lsp.start.nrepl

<a href='https://typedclojure.org'><img src='../../doc/images/part-of-typed-clojure-project.png'></a>

<p>
  <a href='https://www.patreon.com/ambrosebs'><img src='../../doc/images/become_a_patron_button.png'></a>
  <a href='https://opencollective.com/typedclojure'><img src='../../doc/images/donate-to-our-collective.png'></a>
</p>

Connects an editor to a typed.clojure.lsp server running in an nREPL. It is used by a
project's `:typedclojure-lsp` babashka task, which the `.typedclojure-lsp/start` script runs.
See [typed/clojure.lsp](../clojure.lsp/README.md) for setup.

`-main` finds `.nrepl-port` in the working directory or one of its parents, asks that nREPL to
run `typed.clojure.lsp/start!` with its streams connected to a loopback socket that this process
opens, and relays this process's stdio over that socket.

This library runs under [babashka](https://babashka.org) or on the JVM with `clojure`. Babashka is
preferred because it starts much faster, which matters because the editor launches the server on
every session. The JVM also works, for example if babashka is not installed.

## Releases and Dependency Information

Latest stable release is 1.4.2.

* [All Released Versions](https://clojars.org/org.typedclojure/typed.clojure.lsp.start.nrepl)

[deps.edn](https://clojure.org/reference/deps_and_cli) JAR dependency information:

```clj
  org.typedclojure/typed.clojure.lsp.start.nrepl {:mvn/version "1.4.2"}
```

[deps.edn](https://clojure.org/reference/deps_and_cli) Git dependency information:

```clj
  org.typedclojure/typed.clojure.lsp.start.nrepl
  {:git/url "https://github.com/typedclojure/typedclojure"
   :deps/root "typed/clojure.lsp.start.nrepl"
   :git/tag "1.4.2"
   :git/sha "b35a73fe51301f1f5188f249dabb1d2d689522e9"}
```

[Leiningen](https://github.com/technomancy/leiningen) dependency information:

```clojure
[org.typedclojure/typed.clojure.lsp.start.nrepl "1.4.2"]
```

[Maven](https://maven.apache.org/) dependency information:

```XML
<dependency>
  <groupId>org.typedclojure</groupId>
  <artifactId>typed.clojure.lsp.start.nrepl</artifactId>
  <version>1.4.2</version>
</dependency>
```

## Documentation

[API Reference](https://api.typedclojure.org/latest/typed.clojure.lsp.start.nrepl/index.html)

## License

Copyright © Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.

Licensed under the EPL (see the file epl-v10.html).
