{% do-not-edit-xml-comment %}
# typed.clojure.lsp

<a href='{◊typedclojure-homepage◊}'><img src='../../doc/images/part-of-typed-clojure-project.png'></a>

<p>
  <a href='https://www.patreon.com/ambrosebs'><img src='../../doc/images/become_a_patron_button.png'></a>
  <a href='https://opencollective.com/typedclojure'><img src='../../doc/images/donate-to-our-collective.png'></a>
</p>

## Usage

typed.clojure.lsp runs inside a JVM you already have running. The editor starts a
`.typedclojure-lsp/start` script in your project, which runs the `:typedclojure-lsp` task
from your `bb.edn`. That task connects to the nREPL in your project.

1. Add the connector to your `bb.edn`. It is in the `typed/clojure.lsp.start.nrepl` directory of
   the typedclojure repository:

   ```clj
   {:deps {org.typedclojure/typed.clojure.lsp.start.nrepl
           {:git/url "{◊typedclojure-git-https-url◊}"
            :deps/root "typed/clojure.lsp.start.nrepl"
            :git/tag "<release-tag>"
            :git/sha "<release-sha>"}}
    :tasks {typedclojure-lsp {:requires ([typed.clojure.lsp.start.nrepl])
                              :task (typed.clojure.lsp.start.nrepl/-main)}}}
   ```

2. Create `.typedclojure-lsp/start` at the project root and make it executable:

   ```sh
   #!/usr/bin/env bash
   root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
   cd "$root" && exec bb typedclojure-lsp "$@"
   ```

3. Start an nREPL that has `typed.clojure.lsp` on its classpath. For example, add this
   library to your `deps.edn` and run `clojure -M:nREPL`. The nREPL writes `.nrepl-port`
   in the project.

4. Point your editor at `.typedclojure-lsp/start`. For Neovim, see
   [docs/neovim-testing.md](docs/neovim-testing.md).

The task finds `.nrepl-port` in the project directory or one of its parents. If it finds none,
the server reports the directory it looked in.

See [docs/neovim-testing.md](docs/neovim-testing.md) for the architecture and a test checklist.

## Releases and Dependency Information

Latest stable release is {◊typedclojure-stable-mvn-version◊}.

* [All Released Versions](https://clojars.org/{◊typedclojure-group-id◊}/typed.clojure.lsp)

[deps.edn](https://clojure.org/reference/deps_and_cli) JAR dependency information:

```clj
  {◊typedclojure-group-id◊}/typed.clojure.lsp {:mvn/version "{◊typedclojure-stable-mvn-version◊}"}
```

[deps.edn](https://clojure.org/reference/deps_and_cli) Git dependency information:

```clj
  {◊typedclojure-group-id◊}/typed.clojure.lsp
  {:git/url "{◊typedclojure-git-https-url◊}"
   :deps/root "typed/clojure.lsp"
   :git/tag "{◊typedclojure-stable-mvn-version◊}"
   :git/sha "{◊typedclojure-stable-sha◊}"}
```

[Leiningen](https://github.com/technomancy/leiningen) dependency information:

```clojure
[{◊typedclojure-group-id◊}/typed.clojure.lsp "{◊typedclojure-stable-mvn-version◊}"]
```

[Maven](https://maven.apache.org/) dependency information:

```XML
<dependency>
  <groupId>{◊typedclojure-group-id◊}</groupId>
  <artifactId>typed.clojure.lsp</artifactId>
  <version>{◊typedclojure-stable-mvn-version◊}</version>
</dependency>
```

## Documentation

[API Reference](https://api.typedclojure.org/latest/typed.clojure.lsp/index.html)

## License

Copyright © Ambrose Bonnaire-Sergeant, Rich Hickey & contributors.

Licensed under the EPL (see the file epl-v10.html).
