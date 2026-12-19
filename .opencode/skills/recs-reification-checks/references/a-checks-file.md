# A checks file

epic-1-checks.md, the reification checks of the first epic, the catalogue served over gRPC, written from `EX-34: Serve the catalogue over HTTP and gRPC` alone:

    1. Ask the catalogue over gRPC for a book it holds: it answers with the book, as `EX-34: Serve the catalogue over HTTP and gRPC` says.
    2. Ask the catalogue over gRPC for a book it does not hold: it answers that it holds no such book.
