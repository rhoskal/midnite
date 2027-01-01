A client must get each response while stdin is still open. No banners,
compiler messages or other unframed output may appear on stdout.

  $ node lifecycle.mjs

Diagnostics use the checked buffers and disk imports, and are replaced per URI.

  $ node diagnostics.mjs

A client that supports file watching can report changes to unopened imports.

  $ node watch.mjs

Formatting and shutdown need not wait for a blocked import. Cancel old results.

  $ node busy.mjs

Only configured compiler sources are checked as standard library modules.

  $ node library.mjs

Hover uses checked declarations. Document symbols only require a successful parse.

  $ node declarations.mjs

Definitions and hovers on uses follow the checked binding across modules.

  $ node navigation.mjs

Completion and signature help work before the current expression is finished.

  $ node completion.mjs

Hover, completion and signature help show the same documentation in the client's format.

  $ node documentation.mjs

References and versioned edits use only current, checked bindings.

  $ node refactor.mjs

Applying formatting edits to the current buffer matches midnite fmt --stdin.

  $ node formatting.mjs

An EOF in a message body is a transport error, not a clean disconnect.

  $ printf 'Content-Length: 10\r\n\r\n{' | midnite lsp >out 2>err
  [123]
  $ test ! -s out && test -s err
