# Ancillary validation

Use the same Perl for every build. From a fresh checkout, build Decoder and
Encoder, then run:

```
perl Perl/author_tools/test_ancillary.pl --jobs 8 --report /tmp/ancillary-corpus.json
```

The helper uses that checkout's core blibs and verifies their locations and
minimum version (7.009). It builds and tests Path, Merger and Splitter with
bundled compression libraries. It then creates their distributions, extracts
them outside the repository, and repeats the parallel builds and tests.
Path's package is also tested through a fresh standalone Tie configuration.
Incremental builds exercise the shared recursive dependency rules.

Run this in a disposable checkout: configuration creates source links, builds
create objects, and each distribution's current archive is replaced. The
helper does not clean a developer's checkout or install modules globally.

## Differential corpus checks

After the package checks, the helper runs `test_ancillary_corpus.pl`. It uses
the core's packed packet corpus, historical Encoder packets from
`Decoder/t/195_backcompat.t`, and the larger anonymized structures loaded by
`Sereal::BulkTest`. The latter are encoded as repeated references using every
supported protocol, both uncompressed and compressed. Identical packets are
tested once; the report records named and distinct packet counts.

Decoder is the reference, with `no_thaw_objects` enabled to suppress `THAW`
callbacks during decoding. Merger is checked with string deduplication enabled
and disabled. Iterator is checked through complete decoding and array walks;
Path through root and indexed array queries. Splitter is checked at small
and large chunk sizes. Values, classes, scalar-slot aliases and graph sharing
are compared with the core comparison helper and canonical encoding.
References to the actual array slots are compared: copying an expected slice
would erase its scalar aliases and give an incorrect oracle.

Tie is checked through bounded lazy traversal: logical sizes, hash membership,
scalar values and up to four children through two levels. Its proxy identity
and weak-edge limitations are documented in its POD. Full materialization
of arbitrary tied graphs would make cycles or shared DAGs unbounded.
Leaves use the core value comparator, including reference types, classes,
regexp spelling and UTF-8 flags. They do not require identical re-encoding:
fetching a tied value can copy singleton scalars and change their encoding
without changing the value. Bare compiled regexp types are checked explicitly.
On older Perl without hybrid tied regexp scalars, Tie eagerly decodes selected
values from documents containing bare regexps, preserving their compiled type
and reference depth. Ordinary regexp references remain lazy.

Raw navigation of frozen objects exposes the encoded FREEZE arguments. The
Decoder's additional diagnostic class-name slot in `THAW_args` is excluded
only from that raw-navigation projection; complete object decoding still
compares the entire wrapper. Splitter accepts unblessed array roots, so other
root types are counted as inapplicable rather than treated as passing splits.
Concatenated-document fixtures exercise their first complete document.

The optional JSON report contains every operation failure and every packet
the reference Decoder rejected. Failure records include exact packet bytes
as hexadecimal, including generated inputs whose hash order can vary.
Rejections include foreign native
long-double layouts; inspect their reasons for the platform being tested.
No failing ancillary operation is silently skipped. Keep generated reports
outside the repository.

The corpus check can also run directly after building all modules, with their
blib directories on `PERL5LIB`. CI runs the complete helper on threaded and
unthreaded Perl, including the minimum supported version, and in its 32-bit,
long-double and quadmath jobs. Its result is part
of the required `Perl release checks` aggregate. Distribution versions remain
independent of the core version; use developer releases for this build and
packaging update before publishing stable ancillary releases.
