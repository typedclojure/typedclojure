<!-- DO NOT EDIT! Instead, edit `dev/resources/root-templates/typed/scittle.checker/README.md` and run `./script/regen-selmer.sh` -->
# typed.scittle.checker

<a href='https://typedclojure.org'><img src='../../doc/images/part-of-typed-clojure-project.png'></a>

<p>
  <a href='https://www.patreon.com/ambrosebs'><img src='../../doc/images/become_a_patron_button.png'></a>
  <a href='https://opencollective.com/typedclojure'><img src='../../doc/images/donate-to-our-collective.png'></a>
</p>

A type checker for Scittle forms, built on typed.scittle.analyzer and typed.scittle.runtime. Experimental: it infers the types of constants, vectors and annotated symbols, and checks them against an expected type.

Try it in the browser: [the typed.scittle REPL](https://typedclojure.github.io/typedclojure/typed/scittle.checker/web/index.html).

## Releases and Dependency Information

Latest stable release is 1.4.2.

* [All Released Versions](https://clojars.org/org.typedclojure/typed.scittle.checker)

[deps.edn](https://clojure.org/reference/deps_and_cli) JAR dependency information:

```clj
  org.typedclojure/typed.scittle.checker {:mvn/version "1.4.2"}
```

[deps.edn](https://clojure.org/reference/deps_and_cli) Git dependency information:

```clj
  org.typedclojure/typed.scittle.checker
  {:git/url "https://github.com/typedclojure/typedclojure"
   :deps/root "typed/scittle.checker"
   :git/tag "1.4.2"
   :git/sha "b35a73fe51301f1f5188f249dabb1d2d689522e9"}
```

[Leiningen](https://github.com/technomancy/leiningen) dependency information:

```clojure
[org.typedclojure/typed.scittle.checker "1.4.2"]
```

[Maven](https://maven.apache.org/) dependency information:

```XML
<dependency>
  <groupId>org.typedclojure</groupId>
  <artifactId>typed.scittle.checker</artifactId>
  <version>1.4.2</version>
</dependency>
```

## Documentation

[API Reference](https://api.typedclojure.org/latest/typed.scittle.checker/index.html)

## License

Copyright © Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.

Licensed under the EPL (see the file epl-v10.html).
