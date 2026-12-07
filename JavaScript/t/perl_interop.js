// Interoperability with Perl's Sereal (7.011 or later) in both directions.
//
//   SEREAL_PERL="perl -I..." node JavaScript/t/perl_interop.js
//
// SEREAL_PERL is a command line that runs a perl able to load Sereal::Encoder
// and Sereal::Decoder; without it the test is skipped.
"use strict";
var cp = require("child_process");

var perl = process.env.SEREAL_PERL;
if (!perl) {
    console.log("1..0 # SKIP set SEREAL_PERL to a perl command with Sereal 7.011 or later");
    process.exit(0);
}

var Sereal = require("../build/sereal.js");
var wireType = {raw: 0, snappy: 2, zlib: 3, zstd: 4};
var hasZstd = typeof require("zlib").zstdDecompressSync === "function";
if (!hasZstd) console.log("# Zstd interop requires a Node.js build with native Zstd");

var failed = 0, count = 0;
function ok(cond, name, extra) {
    count++;
    console.log((cond ? "ok " : "not ok ") + count + " - " + name + (cond || extra == null ? "" : " # " + extra));
    if (!cond) failed++;
}

// Perl side: "decode" reads hex documents (one per line) and prints a canonical
// JSON summary of each; "encode V CODEC" prints one hex document. The value is
// built in the same shape on both sides; REUSED/IDENTICAL record whether the
// shared array kept its identity.
var PERL = [
    'use strict; use warnings; use Sereal::Encoder; use Sereal::Decoder;',
    'use JSON::PP (); use Scalar::Util qw(refaddr);',
    'binmode STDOUT;',
    'my $json = JSON::PP->new->utf8->canonical->allow_nonref->allow_bignum;',
    'sub value { my $list = [ map { "item $_" } 1 .. 150 ];',
    '  return { list => $list, again => $list, text => "\\x{3bb}\\x{e9}", neg => -67, big => 18446744073709551615,',
    '           min => -9223372036854775808, float => 0.1, half => 0.5, yes => !!1, nil => undef }; }',
    'sub summary { my $v = shift; my $same = refaddr($v->{list}) == refaddr($v->{again}) ? 1 : 0;',
    '  local $v->{again}; delete $v->{again}; local $v->{yes} = $v->{yes} ? "true" : "false";',
    '  return $json->encode([$same, $v]); }',
    'my %codec = (raw => Sereal::Encoder::SRL_UNCOMPRESSED, snappy => Sereal::Encoder::SRL_SNAPPY,',
    '             zlib => Sereal::Encoder::SRL_ZLIB, zstd => Sereal::Encoder::SRL_ZSTD);',
    'my $key = Sereal::Decoder::prepare_checksum_key("javascript interop", "sereal");',
    'if ($ARGV[0] eq "bytes") { my $v = Sereal::Decoder->new->decode(pack "H*", scalar <STDIN>);',
    '    print unpack("H*", $v->[0]), " ", utf8::is_utf8($v->[0]) ? 1 : 0, " ", utf8::is_utf8($v->[1]) ? 1 : 0; }',
    'elsif ($ARGV[0] eq "decode") { while (my $hex = <STDIN>) { chomp $hex;',
    '    my $v = eval { Sereal::Decoder->new({checksum_key => $key, checksum_policy => "die"})->decode(pack "H*", $hex) };',
    '    print defined $v ? summary($v) : "ERROR $@", "\\n"; } }',
    'else { my %opt = (protocol_version => $ARGV[1], compress => $codec{$ARGV[2]}, compress_threshold => 0);',
    '    if (defined $ARGV[3]) { $opt{checksum_key} = $key; $opt{checksum_mode} = 1 + $ARGV[3]; }',
    '    print unpack("H*", Sereal::Encoder->new(\\%opt)->encode(value())), "\\n"; }',
].join("\n");

// SEREAL_PERL is split on whitespace, so its paths can not contain spaces
var perlArgv = perl.trim().split(/\s+/);
function runPerl(args, input) {
    var result = cp.spawnSync(perlArgv[0], perlArgv.slice(1).concat(["-e", PERL], args),
        { input: input || "", encoding: "latin1", timeout: 15000 });
    if (result.error)
        throw new Error("could not run Perl interoperability check: " + result.error.message);
    if (result.status !== 0)
        throw new Error("Perl interoperability check failed: " + result.stderr.trim());
    return result.stdout;
}

function jsValue() {
    var list = [];
    for (var i = 1; i <= 150; i++) list.push("item " + i);
    return { list: list, again: list, text: "λé", neg: -67, big: BigInt("18446744073709551615"),
             min: BigInt("-9223372036854775808"), float: 0.1, half: 0.5, yes: true, nil: null };
}

// what Perl's summary prints for the value, field by field
var EXPECTED = '[1,{"big":18446744073709551615,"float":0.1,"half":0.5,"list":[' +
    jsValue().list.map(function (s) { return '"' + s + '"'; }).join(",") +
    '],"min":-9223372036854775808,"neg":-67,"nil":null,"text":"λé","yes":"true"}]';

function codecs(v) {
    return ["raw", "snappy"].concat(v >= 3 ? ["zlib"] : [], v >= 4 && hasZstd ? ["zstd"] : []);
}

// JavaScript writes, Perl reads
var cases = [], lines = [];
for (var v = 1; v <= 7; v++) {
    codecs(v).forEach(function (codec) {
        cases.push("v" + v + " " + codec);
        lines.push(Buffer.from(new Sereal.Encoder(v, codec).encode(jsValue())).toString("hex"));
    });
}
var results = runPerl(["decode"], lines.join("\n") + "\n").split("\n");
cases.forEach(function (name, i) {
    var got = Buffer.from(results[i] || "", "latin1").toString("utf8");
    ok(got === EXPECTED, "Perl decodes JavaScript " + name, got.slice(0, 160));
});

// Perl writes, JavaScript reads
for (var v = 1; v <= 7; v++) {
    codecs(v).forEach(function (codec) {
        var bytes = new Uint8Array(Buffer.from(runPerl(["encode", String(v), codec]).trim(), "hex"));
        var name = "JavaScript decodes Perl v" + v + " " + codec;
        try {
            var doc = new Sereal.Decoder().decodeDocument(bytes), body = doc.body;
            var want = jsValue();
            var fine = doc.header.version === v && body.again === body.list &&
                JSON.stringify(body.list) === JSON.stringify(want.list) && body.text === want.text &&
                body.neg === -67 && body.big === want.big && body.min === want.min && body.float === 0.1 &&
                // before v5 (no YES tag) Perl writes a boolean copy such as !!1 as the integer 1
                body.half === 0.5 && body.yes === (v >= 5 ? true : 1) && body.nil === null;
            ok(fine && doc.header.type === wireType[codec], name, JSON.stringify(doc.header));
        } catch (e) {
            ok(false, name, e.msg || e.message);
        }
    });
}

var byteDecoder = new Sereal.Decoder({binaryAsUint8Array: true});
var perlData = Buffer.from(runPerl(["encode", "7", "raw"]).trim(), "hex");
var mixed = byteDecoder.decodeDocument(perlData).body;
ok(mixed.list[0] instanceof Uint8Array && mixed.text === "λé",
    "Perl byte strings and UTF-8 text retain distinct JavaScript types");
var mixedWire = new Sereal.Encoder().encode([mixed.list[0], mixed.text]);
ok(runPerl(["bytes"], Buffer.from(mixedWire).toString("hex")) === "6974656d2031 0 1",
    "Perl sees the original bytes and UTF-8 flag after JavaScript re-encoding");

var key = Sereal.Checksum.prepareKey(new Uint8Array(Buffer.from("javascript interop")), new Uint8Array(Buffer.from("sereal")));
var decoder = new Sereal.Decoder({ checksumKey: key, requireChecksum: true });
var signedLines = [], signedNames = [];
[6, 7].forEach(function (version) {
    for (var type = 0; type <= 2; type++) {
        codecs(version).forEach(function (codec) {
            var name = "v" + version + " " + codec + " checksum type " + type;
            var options = { checksumKey: key, checksumType: type };
            var output = new Sereal.Encoder(version, codec, options).encode(jsValue());
            signedLines.push(Buffer.from(output).toString("hex"));
            signedNames.push(name);
            try {
                var input = new Uint8Array(Buffer.from(runPerl(["encode", String(version), codec, String(type)]).trim(), "hex"));
                var doc = decoder.decodeDocument(input);
                ok(doc.header.type === 8 + wireType[codec] &&
                    doc.header.checksum_type === type && doc.body.text === "λé" && doc.body.list === doc.body.again,
                    "JavaScript verifies Perl " + name);
            } catch (e) {
                ok(false, "JavaScript verifies Perl " + name, e.msg || e.message);
            }
        });
    }
});
var signedResults = runPerl(["decode"], signedLines.join("\n") + "\n").split("\n");
signedNames.forEach(function (name, i) {
    var got = Buffer.from(signedResults[i] || "", "latin1").toString("utf8");
    ok(got === EXPECTED, "Perl verifies JavaScript " + name, got.slice(0, 160));
});

if (failed) process.exitCode = 1;
console.log(failed ? "# " + failed + " of " + count + " failed" : "# all " + count + " passed");
