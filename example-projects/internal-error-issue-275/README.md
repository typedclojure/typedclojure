# Internal error with `t/Any` operands

Regression example for https://github.com/typedclojure/typedclojure/issues/275

Type checking `compare` over two `t/Any` arguments used to crash the checker with
`Invalid reference state`. Internal errors are now reported as type errors instead.

## Usage

```clojure
script/test
```
