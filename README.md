# frp-quartet

# Problem

Category theory proved to be a successfull framework for modelling numerous programming concepts.
Modelling of a concept of Reactive Programming, could also be approached with such framework.
Below, we try to define Reactive Programming with category theoretic notions, and derive reactive programming library from there.
You can call it deliberate category theory-driven development of the library.

# Reactive programming in category theory terms

## Values changing over time

`E x -> E y -> E (x, y)` which expands to `E x1 -> E x2 -> ... -> E xn -> E (x1, x2, ... , xn)`
`E ()` which is unit *not* changing over time, or no value really, as it can hold only the same unit value over time

Which is a monoidal category since:
  - objects being `E a` for every Haskell type `a`
  - morphisms being bijection between Haskell types with identity morphism being identity bijection
  - tensor product being `(,)` with unit `()`

`a -> E a` - a functor from the category of haskell types and bijections between them to category E

## Occurences of values in time

`S x -> S y -> S (Either x y)` which expands to `S x1 -> S x2 -> ... -> S xn -> S (Either x1 x2 ... xn)`
`S Void` wich is no occurrences in time, as `Void` cannot occur

Which is a monoidal category since:
  - objects being `S a` for every Haskell type `a`
  - morphisms being bijection between Haskell types with identity morphism being identity bijection
  - tensor product being `Either` with unit `Void`

## Relation between values changing over time and occurences of values in time

`E x -> S y -> S (x, y)` which expands to `E x1 -> E x2 -> ... -> E xn -> S y -> S (x1, x2, ..., xn, y)`

Which is an actegory `E` acting on category `S` since:
  - `E` is monoidal category
  - ?



`(x -> y) -> E x -> E y`
`(x -> y) -> S x -> S y`
# Reading


  1. https://duplode.github.io/posts/divisible-and-the-monoidal-quartet.html
  1. http://h2.jaguarpaw.co.uk/posts/alternatives-convert-products-to-sums/
