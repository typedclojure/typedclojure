{% do-not-edit-xml-comment %}
# typed.clojure.lsp.start.nrepl

<a href='{◊typedclojure-homepage◊}'><img src='../../doc/images/part-of-typed-clojure-project.png'></a>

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

Latest stable release is {◊typedclojure-stable-mvn-version◊}.

* [All Released Versions](https://clojars.org/{◊typedclojure-group-id◊}/typed.clojure.lsp.start.nrepl)

[deps.edn](https://clojure.org/reference/deps_and_cli) JAR dependency information:

```clj
  {◊typedclojure-group-id◊}/typed.clojure.lsp.start.nrepl {:mvn/version "{◊typedclojure-stable-mvn-version◊}"}
```

[deps.edn](https://clojure.org/reference/deps_and_cli) Git dependency information:

```clj
  {◊typedclojure-group-id◊}/typed.clojure.lsp.start.nrepl
  {:git/url "{◊typedclojure-git-https-url◊}"
   :deps/root "typed/clojure.lsp.start.nrepl"
   :git/tag "{◊typedclojure-stable-mvn-version◊}"
   :git/sha "{◊typedclojure-stable-sha◊}"}
```

[Leiningen](https://github.com/technomancy/leiningen) dependency information:

```clojure
[{◊typedclojure-group-id◊}/typed.clojure.lsp.start.nrepl "{◊typedclojure-stable-mvn-version◊}"]
```

[Maven](https://maven.apache.org/) dependency information:

```XML
<dependency>
  <groupId>{◊typedclojure-group-id◊}</groupId>
  <artifactId>typed.clojure.lsp.start.nrepl</artifactId>
  <version>{◊typedclojure-stable-mvn-version◊}</version>
</dependency>
```

## Documentation

[API Reference](https://api.typedclojure.org/latest/typed.clojure.lsp.start.nrepl/index.html)

## License

Copyright © Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.

Licensed under the EPL (see the file epl-v10.html).
