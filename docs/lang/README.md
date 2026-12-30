# Raven language guides

Choose a guide for the task you want to try.

## Start here

* [Introduction](../introduction.md)
* [Language features](features/index.md)
* [Language reference](reference/index.md)
* [Raven for absolute beginners](../raven-for-absolute-beginners.md)
* [Raven for C# developers](../raven-for-csharp-developers.md)
* [Authoring Raven macros](../macro-authoring.md)
* [Domain modeling](domain-modeling.md)
* [Style guide](style-guide.md)

## Build something

Workload guides teach the language in an application context:

- [Build applications with Raven](../workloads/index.md)
- [Build a Web API with ASP.NET Core](../workloads/web-api.md)

## Example: parse a port number

```raven
import System.Console.*

func Main() -> () {
    let result = match ParsePort("8080") {
        Ok(let port) => "Listening on $port"
        Failure(let err) => "Invalid port: $err"
    }

    WriteLine(result)
}

func ParsePort(text: string) -> Result<int, string> {
    return int.Parse(text) match {
        Ok(let value) => Ok(value)
        Failure(_) => Failure("not a number")
    }
}
```
