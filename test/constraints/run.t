Every Comparable promise must yield both an order and equality. Try
all possible prerequisites with and without structural equality.

  $ ./matrix.exe public
  4/8 legal tables, 54 signatures, 324 inferred and written calls

Now hide the constructor, store a function and independently vary the
prerequisites of both providers. A structural type can wrap its payload
in another box on every recursive step. Check all depths via profiles.

  $ ./matrix.exe opaque
  10/16 legal tables, 161 signatures, 966 inferred and written calls

Keep the constructor hidden, replace the function with a plain field and
ask the compiler to compare it. The declared promises must suffice for
that field even if no external caller could observe the problem today.

  $ ./matrix.exe fields
  6/16 legal tables, 89 signatures, 534 inferred and written calls
