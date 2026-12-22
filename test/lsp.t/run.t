A client must get each response while stdin is still open. No banners,
compiler messages or other unframed output may appear on stdout.

  $ node lifecycle.mjs

Diagnostics use the checked buffers and disk imports, and are replaced per URI.

  $ node diagnostics.mjs

Applying formatting edits to the current buffer matches midnite fmt --stdin.

  $ node formatting.mjs

An EOF in a message body is a transport error, not a clean disconnect.

  $ printf 'Content-Length: 10\r\n\r\n{' | midnite lsp >out 2>err
  [123]
  $ test ! -s out && test -s err
