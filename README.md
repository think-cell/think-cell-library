# thinkcell public library

This library contains several core C++ utilities that we at *thinkcell Software* have developed and find useful.
It mostly covers ranges, but you will see that it also contains other handy features.

We continuously improve our library as part of our daily work, and whenever we gain new insights, we add them as we go.
To get in touch with other programmers, we regularly [give talks about our ideas](https://www.thinkcell.com/career/talks/), using this library as a reference.

We consider the library to be production-quality code, but it is important to know that we do not strive for stable interfaces. Being free of such constraints is an important requirement for further enhancements.

Clean and expressive code makes reasoning about it - and thus further progress - easier. Therefore, we adopt the latest language features quickly if it helps the case.

This library has been made publicly available as an example of modern C++ coding techniques and as a source of inspiration for other library writers. And of course because we are proud of it!

The documentation is currently lacking and we are working on that. We will publish usage examples on our new [developer blog](https://www.thinkcell.com/devblog) and will merge them into the library as comments.

## Usage

Prerequisites:
- boost (we tested with [1.87.0](https://www.boost.org/users/history/version_1_87_0.html))
- C++23 compiler

To use the library, add the *tc/* folder as an include directory to your project and then `#include` the header with the desired functionality.
We currently do not support calling `add_subdirectory()` on this repository folder (we assume it's always top-level).

See *CMakeLists.txt* for necessary compiler flags.

Tested with
- MSVC 19.50 (Visual Studio 2026 18.2.2)
- GCC 16.01
- GCC 16.2
- Clang 21.1.8
- Clang 23.1.5
- AppleClang 17.0.0.17000604

`range.example.cpp` provides a good entry point to get started quickly. If you want to see more examples, there are some unit tests in `tc/*.t.cpp`.

## Contributions

If you propose a change that improves correctness or standard-conformance, we encourage you to make a pull request.
But please understand that, for the above-mentioned reasons, we are not keen on workarounds to accommodate outdated compilers.

Does hacking our library give you a kick, and do you think you can contribute more? We are a friendly and driven bunch of C++ enthusiasts with a knack for elegant algorithms, and we are always looking for [new colleagues](https://www.thinkcell.com/career/tech).

