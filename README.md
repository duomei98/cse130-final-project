[![Open in Codespaces](https://classroom.github.com/assets/launch-codespace-2972f46106e565e64193e422d61a12cf1da4916b45550586e14ef0a7c637dd04.svg)](https://classroom.github.com/open-in-codespaces?assignment_repo_id=19676300)
# Project: Nano Extensions

For your project, you will start from the Nano evaluator from HW4,
and add multiple fun features to it:

- Features to pick from are described below.
- The *number of features* you add must be *equal to the number of people* on your team
  (so, each team member is responsible for one feature, although collaboration is encouraged).

The main difference between the project and the homework assignments is that there's **no scaffolding**:

- no starter code (apart from the HW4 starter code)
- no detailed instructions for how to structure your code
- no ready-to-run tests

We do give some hints below on which concepts / data structures might come in handy,
and give some examples of Nano files your system should handle,
but **it's up to you** to:

- research the necessary concepts and algorithms (not all of them were covered in class!)
- make decisions on the exact behavior of your extension
- design the extension from scratch (add modules / datatypes / functions)
- figure out a good set of test cases to exercise your extension
- figure out how to debug the code if doesn't behave the way you want

The goal is to give you a more realistic software development experience
in the context of functional programming and implementing a programming language.
This is **challenging by design**, but there are two things that will help you:

1. You are **allowed and encouraged** to use AI programming assistants and/or chat bots.
   The recommended way to work on the project is use a chatbot (ChatGPT, Claude)
   from the very beginning to brainstorm the high-level ideas and design of the extension:
   e.g. ask it "Which concepts do I need to know?", "Which algorithms / libraries should I use?"
   Make sure to ask it to *explain all the concepts* involved
   and don't forget to *challenge the design decisions* it makes
   (we will ask you to explain / justify those things during the presentation).
   Through this top-down, interactive discussion, you should eventually arrive at code that you fully understand.

2. We are **not asking for perfection**.
   What we're going to be looking for during the presentation is:

      - you understand the behavior your extension should have
      - you understand the high-level ideas / algorithms involved
      - you understand all the code in your project
      - you understand where the major design decision were, can justify the decisions you made, and explain what the alternatives were
      - you know which tests exercise different behaviors / corner cases of your extension
      - if your code doesn't work perfectly, you are aware of its limitations and have test cases that illustrate them

**The main goal is to have fun coding!**

## Extension 1: Parsing with Combinators

In this extension you will **replace** the existing HW4 parser (which is implemented using the Happy parser generator)
with a monadic, combinator-based parser, implemented using the `Parsec` Haskell library.

### Hints

1. The [Parsec page](https://hackage.haskell.org/package/parsec) has several links to excellent blog posts / book chapters on how to use Parsec.
   Start by reading at least one of those!
2. The old Happy-based parser is in files `Lexer.x` and `Parser.y`.
   You should remove those files from the project,
   but before you remove them, you should inspect `Parser.y` to see how the grammar is defined;
   this will help you understand how your parser should behave, e.g. what the precedence and associativity of different binary operators should be.
   You might want to steal some ideas, e.g. the distinction between atomic expressions, application-level expressions, and other expressions.
3. You will also need to modify `project.cabal` to remove the dependency on the parser generator (`build-tools: alex, happy`)
   and add a dependency on the `Parsec` library.
4. We recommend using a separate lexer to split the string into tokens before parsing.
   The function to look for is `makeTokenParser` inside the `Text.ParserCombinators.Parsec.Token` module.
   This will take care of annoying things like whitespace handling for you.
   But beware of one **caveat**: to parse numbers, we recommend using `natural` instead of `integer` parser from that module
   because their `integer` parser something like `+ 5` like a single integer (positive five).
   It's okay to not handle *negative number literals* at all, we don't need them in Nano.
5. We recommend using `Parsec`'s function `buildExpressionParser` to handle the binary operators of Nano (their precedence and associativity);
   it is possible to encode all those manually by splitting your expression parser into many precedence levels,
   but that's annoying / verbose.

### Testing

Your parser is supposed to have the same behavior as the old Happy-based parser,
and in particular be able to parse the test files from HW4
(so the old test suite should still pass when you replace the parser).

## Extension 2: Pattern Matching

In this extension you will add pattern matching and `case` expressions to the Nano language.
For example, you should be able to evaluate the following Nano program:

```haskell
let len xs = case xs of
                [] -> 0 ;
                y:ys -> 1 + len ys
in
let l = [1, 2, 3, 4] in
len l
```

- The **syntax** of the case expression is the same as in Haskell,
  expect that to simplify the parsing, we require that different branches be **separated by a semicolon**
  (in Haskell the semicolon is acceptable but not required when the branches are on separate lines).
- The **semantics** (behavior) of the case expression should be the same as in Haskell.

### Hints

1. Review the notion of patterns and pattern matching from the lecture:
   What is a pattern? Ho do we match a pattern against a value?
   What is the result of a successful pattern match?
2. We recommend using the `Maybe` monad to implement a `match` function
   that matches a value against a pattern
   (and then use this function to evaluate a case expression).
3. You can assume that the case expression has at least one branch (this can be enforced by the parser).
4. Recall that inside a pattern every variable should appear at most once.
   For now you can assume that that's the case, or you can throw a runtime error if a variable is repeated.
5. Once you have implemented pattern matching,
   you could remove `VPrim` from the language and implement the prelude functions `head` and `tail` in Nano itself!

### Testing

Add your own test files (Nano programs with case expressions).
Don't forget that pattern matching should work for all types except functions!

## Extension 3: Type Checking

In this extension you will implement *type checking* and *type inference* for Nano.
The goal is to be able to check our programs and find all the type errors before running them
(so that the interpreter never has to throw those runtime type errors!)

### Hints

1. To represent Nano types, you probably want to introduce a datatype with constructors for int, bool, lists, function types,
  as well as *type variables*, which you will use to represent as-yet unknown types during type inference.
2. The algorithm you should implement is called *Hindley-Milner Type Inference*.
  Start by reading about it on [Wikipedia](https://en.wikipedia.org/wiki/Type_inference),
  in these [blog](https://bernsteinbear.com/blog/type-inference/) [posts](https://blog.stimsina.com/post/implementing-a-hindley-milner-type-system-part-1),
  or ask a chat bot about it.
3. Important concepts you'll need to understand and represent/implement in your code (make sure you understand those, we'll ask about them!):
      - *typing context* (also called *typing environment*) is like the runtime environment in `eval`, but maps program variables to their *types* (instead of their values);
      - a *(type) substitution* maps *type variables* to types; this is how the type inference algorithm keeps track of the information it has already learned about unknown types;
      - *(type) unification* is similar to pattern matching, but on types instead of runtime values; unification is used to check if two types match and to figure out what type variables should be substituted with;
      - *occurs check* is a special kind of unification error you shouldn't forget to check for (look it up!)
4. Your main function should be `infer` that takes a typing context and a Nano expression, and infers the type of the expression in the context.
  We *strongly recommend* to make this function monadic, using a combination of *error handling* (to handle type errors)
  and *state* (to keep track of the current type substitution).
  Without monads this function gets *extremely tedious* to implement.
5. The full Hindley-Milner Type Inference infers *polymorphic types* for let-defined functions.
  For example, the following program type-checks successfully with full Hindley-Milner:
  `let id x = x in (if id True then id 0 else id 1)` (i.e. we can use `id` with both `Bool` and `Int` arguments in the same program).
  We **do not expect** you to implement this,
  i.e. it's okay if your type checker rejects the program above,
  because the first time you use `id` with a `Bool` argument, it decides that it's a `Bool -> Bool` function.
  But this is a trade-off:
  adding polymorphism requires some extra work
  (you need to *generalize* the types of let-bound functions and then *instantiate* them when you use them),
  but on the other hand, it will save you some work when you implement type checking for binary operations and prelude functions,
  because they can just be encoded as (polymorphic) function types, and do not require hard-coded rules.
  So it's up to you!


### Testing

- All the HW4 test files should type-check **except** `t4.hs`, which has an undefined variable.
- Of course you should add your own test files, especially with all different kinds of type errors.

## Extension 4: REPL

For this extension, you will implement a *Read-Eval-Print Loop* (REPL) for Nano,
similar to `ghci` for Haskell.
This should be a standalone executable, so the entry point for the REPL is the `main` function inside `bin/Main.hs`.

The HW4 starter code already contains a rudimentary version of a REPL that would evaluate a Nano expression you enter;
you tasks is to extend the REPL to support **commands**.
A command is anything that starts with a `:`, e.g. `:quit` or `:load`.

The only mandatory command we ask you to support is `:load <filename>`.
Just like in `ghci`, this command loads all top-level definitions from a source file into your current REPL session,
so that you can use them in the expressions you evaluate later.
For example, assume you have a file `Fold.nano` with the following content:

```haskell
foldr =
  let foldr' f b xs = if xs == []
                        then b
                        else let h = head xs in
                             let t = tail xs in
                               f h (foldr' f b t)
  in
     foldr'
,
add =
  let add' x y = x + y in
      add'
,
myList =
  [1, 2, 3, 4, 5]
```

Then your REPL should support an interaction like this:

```
nano> :load Fold.nano
Ok, loaded definitions: foldr, add, myList
nano> foldr add 0 myList
15
```

Apart from `:load`, you can decide which other commands you want to implement.
Do check out the "Feature Interaction" section though.

### Hints

1. To **run** the executable target of your project, you can use `stack run`.
2. It is expected that later definitions inside the same file can mention previous definitions;
   also, all definitions can mention `prelude` functions,
   such as `head` and `tail`.
3. As you can see from the example above,
   you don't need to support recursion at the level of a top-level definition
   (you can always pack it inside an inner `let`),
   but if you want to make your top-level definitions behave equivalently to `let`s
   (i.e. have arguments and be recursive), feel free to do that!
4. Make it your own! Play with the welcome message, the prompt, colors, or add some fun commands!

## Feature Interaction

### Pattern Matching + Parsing

If you're implementing pattern matching, you'd need to add it to your parser.
This should be pretty easy to do if you're implementing your own parser;
otherwise you'll need to modify `Lexer.x` and `Parser.y`,
which is a little bit annoying, but you should be able to figure it out!

If you're feeling adventurous, you can try implementing a new-line/indentation-sensitive parser (like in Haskell),
which can parse case expressions without the semicolons,
but this is very advanced.

### REPL + Parsing

If you're implementing a REPL, you will need to extend the parser to parse a sequence of definitions from a file.
As you can see from the example above, our suggested syntax has the definitions separated by commas,
which makes them easier to parse
(same reason why branches are separated by semicolons in the "Pattern Matching" extension).
If you're feeling adventurous, you can try implementing a parser that works without the commas,
but this is very advanced.

### Pattern Matching + Type Inference

If you're implementing pattern matching, your type checker has to handle case expression.
The typing rules for case expressions are the same as in Haskell
(the type of the cased expression should match the patterns, and all the branches should have the same type).
Your type checker can also check that patterns don't have repeated variables.

### REPL + Type Inference

If you're implementing both type inference and a REPL,
you should be type-checking the definitions that you load,
aborting the load and printing a type error if any of the definitions is ill-typed.
You should also implement a `:type` command in your REPL,
so that `:type expr` prints out the type of expression `expr`.
