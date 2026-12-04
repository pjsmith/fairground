# Clojure style and design

## App design

Fairground uses deps.edn

The deps.edn is equipped with aliases allowing the user to build and run the system in various modes: test, nrepl, dev etc

### Dev content and user.clj

Running or building the system with a :dev alias should include a suite of development-relevant code. Tools, a verbose logging system, and a user.clj.

These are all located in the dev/ folder alongside the src/ folder. dev/ is only included when the :dev alias is specified.

## Code philosophy

### Build or import?

We use common or standard Clojure libraries where possible. If we're tempted to import a library for a few lines of code, though, it's possibly better just to write the few lines in place.

Use a library if correctness is important and the library has put in the work.

Use a library if consistency with some other system is important and the library ensures that.

Use a library if it's complex or time-consuming or verbose to implement the functionality that the library provides.

### Functions vs macros

Functions are simpler than macros. Use functions unless there's a really good reason to use a macro.

### Data 

Data is better than functions. Code is a means of generating or transforming data. If we can see the data we can debug easily. The system should be divided into code that transforms or generates data and data 'sinks' that store it (in memory or persistently). Always think about ways to support seeing or dumping the data as it flows through the system.

## Tools

We use standard tools for linting and formatting. cljfmt, eastwood, no house style, just vanilla.

This kind of standardisation should be run on every commit, and should be part of the CI pipeline.

## Testing

Unit tests are sometimes useful. Integration tests covering actual workflows are more reliable. If it's hard to build or run integration tests, that's a sign to change the structure of the software so that it's easier. It's worth investing in tooling and design or redesign to ensure we can test honestly and thoroughly.

