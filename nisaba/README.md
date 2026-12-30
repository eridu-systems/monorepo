# Nisaba

JSON, YAML, TOML, CSV, XML and HTML as aeson `Value`s, queried with list comprehensions.

```haskell
[item ! "name" | item <- each (yaml file ! "items")]
[row ! "id" | row <- each (csv file), row ! "status" == "failed"]
[link ! "attributes" ! "href" | link <- every "a" (html page)]
```

`valueOf [#name "bolt", #sizes [3, 5]]` builds a value.

Named after the Sumerian goddess of writing and grain.
