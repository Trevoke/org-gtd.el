# An I/O record

```org
* ?loan-slip A loan slip
:PROPERTIES:
:KIND: IO
:END:
Each loan slip is one line: the book's barcode, a space, and the day the book is due back.

Format: ABNF (RFC 5234), for the slip printed when a book is lent. date-fullyear, date-month and date-mday are as RFC 3339 gives them.

    slip     = barcode SP due LF
    barcode  = 8DIGIT
    due      = date-fullyear "-" date-month "-" date-mday

Each rule:
- barcode: the book's barcode. It has no default.
- due: the day the book is due back. It has no default.

The writer writes one slip for each book lent.

Example:

    31000417 2026-12-23

The book 31000417 is due back on 23 December 2026.

Example, refused:

    3100041 2026-12-23

The barcode has seven digits; the slip is out of the form at barcode.
```

Why each part is there:

- The title names what it gives the form of; the first sentence states the decision.
- "Format:" gives the notation and the standard that defines it, then what the form is for, so a reader knows how to read the grammar.
- The grammar or schema stands indented four spaces in a paragraph of its own.
- Each entry says what one key means and its default; each is a section, cited by its key (§due). The list opens with its notation's word: rule, member, section, field or exit status.
- "The writer" says what the grammar cannot.
- Each example is followed by a paragraph that reads it; a refused example says where the text is out of the form, wherever a business rule refuses such a text.
