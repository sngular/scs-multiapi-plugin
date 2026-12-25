# SCS MultiAPI Plugin

Generate Java code from OpenAPI and AsyncAPI specifications automatically.

## What is SCS MultiAPI?

The SCS MultiAPI Plugin is a Maven and Gradle plugin that automates the generation of:
- REST API controllers and models (from OpenAPI specs)
- Message producers and consumers (from AsyncAPI specs)
- Validation and serialization code
- Spring Boot integration code

## Key Features

- ✅ OpenAPI 3.0, 3.1 and 3.2 support with extensions
- ✅ AsyncAPI 2.x and 3.0 support with Spring Cloud Stream and Avro schemas
- ✅ Maven and Gradle plugins
- ✅ Spring Boot 2.x, 3.x and 4.x support
- ✅ Spring Cloud Stream integration and Kafka bindings
- ✅ REST clients with RestClient, WebClient and `@HttpExchange`
- ✅ Jackson 2 and Jackson 3 (Spring Boot 4)
- ✅ Lombok, custom validators and Springwolf annotations
- ✅ Reactive types (Mono/Flux)
- ✅ NDJSON and JSON Lines streaming endpoints
- ✅ Load specs from classpath, filesystem, HTTP, Apicurio Registry or a published artifact
- ✅ Multi-file OpenAPI/AsyncAPI support

## Quick Navigation

- **[Getting Started](Getting-Started)** — Installation and first API
- **[Loading specs](LOADING_SPECS)** — Where a contract can live, and how to
  point at it
- **[Spring-Kafka Integration](SPRING_KAFKA_INTEGRATION)** — Spring Cloud
  Stream + Kafka
- **[Architecture](ARCHITECTURE)** — How generation works, for contributors
- **[Additional Information](Additional-Information)** — Every guide, FAQ and
  support link
- **[Configuration reference][readme]** — All plugin options

[readme]: https://github.com/sngular/scs-multiapi-plugin/blob/main/README.md

## Quick Links

- [Maven Plugin](https://mvnrepository.com/artifact/com.sngular/scs-multiapi-maven-plugin)
- [Gradle Plugin](https://plugins.gradle.org/plugin/com.sngular.scs-multiapi-gradle-plugin)
- [GitHub Repository](https://github.com/sngular/scs-multiapi-plugin)
- [Issues & Feature Requests](https://github.com/sngular/scs-multiapi-plugin/issues)

## Current Version

**Latest**: 8.6.0

### Installation

#### Maven
```xml
<plugin>
  <groupId>com.sngular</groupId>
  <artifactId>scs-multiapi-maven-plugin</artifactId>
  <version>8.6.0</version>
</plugin>
```

#### Gradle
```groovy
plugins {
  id 'com.sngular.scs-multiapi-gradle-plugin' version '8.6.0'
}
```

## What's New in 8.6.0

- Array restrictions (`minItems`, `maxItems`, `uniqueItems`) now apply to
  arrays of objects and inline schemas, and nested models are validated with
  `@Valid`.
- `multipleOf` validation is exact for every numeric type.
- Generated HTTP clients that return binary responses now import `Resource`
  correctly, so PDF and other binary responses compile.

## Getting Help

- 📖 Check the [Getting Started](Getting-Started) guide
- 🔍 Search existing [GitHub Issues](https://github.com/sngular/scs-multiapi-plugin/issues)
- 💬 Ask in [GitHub Discussions](https://github.com/sngular/scs-multiapi-plugin/discussions)
- 🐛 Report bugs with detailed examples

## Contributing

We welcome contributions! Please see [CONTRIBUTING.md](https://github.com/sngular/scs-multiapi-plugin/blob/main/CONTRIBUTING.md) for guidelines.

---

**Latest Update**: December 2026 | [View Documentation](Additional-Information)
