package sereal

import (
	"encoding"
	"encoding/binary"
	"errors"
	"fmt"
	"math"
	"os"
	"reflect"
	"runtime"
	"strings"
)

type serealHeader struct {
	doctype     documentType
	version     byte
	suffixStart int
	suffixSize  int
	suffixFlags uint8
	hasChecksum bool // a protocol version 6 checksum envelope follows the suffix
}

func readHeader(b []byte) (serealHeader, error) {

	if len(b) <= headerSize {
		return serealHeader{}, ErrBadHeader
	}

	first4Bytes := binary.LittleEndian.Uint32(b[:4])

	var h serealHeader

	h.doctype = documentType((b[4] >> 4) & doctypeMask)
	h.version = b[4] & 0x0f
	h.hasChecksum = b[4]&checksumFlag != 0

	validHeader := false

	switch first4Bytes {
	case magicHeaderBytes:
		if 1 <= h.version && h.version <= 2 {
			validHeader = true
		}
	case magicHeaderBytesHighBit:
		if h.version >= 3 {
			validHeader = true
		}
	case magicHeaderBytesHighBitUTF8:
		return serealHeader{}, ErrBadHeaderUTF8
	}

	if !validHeader {
		return serealHeader{}, ErrBadHeader
	}

	ln, sz, err := varintdecode(b[5:])
	if err != nil {
		return serealHeader{}, err
	}

	if ln < 0 || ln > len(b)-headerSize-sz {
		return serealHeader{}, ErrCorrupt{errBadOffset}
	}

	h.suffixSize = ln + sz
	h.suffixStart = headerSize + sz

	return h, nil
}

// LooksLikeSereal perofrms a quick and rudimentary check whether the buffer contains a Sereal document
func LooksLikeSereal(b []byte) bool {
	if len(b) < 7 {
		return false
	}

	_, err := readHeader(b)

	return err == nil
}

// A Decoder reads and decodes Sereal objects from an input buffer
type Decoder struct {
	tracked   map[int]reflect.Value
	umcache   map[string]reflect.Type
	tcache    tagsCache
	minOffset int // offsets below this point before the body (or header) being decoded
	depth     int // nesting of the value being decoded
	maxDepth  int // effective MaxRecursionDepth

	// PerlCompat produced a decoded data structure that preserves as much as possible the original Perl structure
	PerlCompat bool
	// DisableReferentialIntegrity produces a decoded data structure where Perl references are never decoded as Go pointers
	DisableReferentialIntegrity bool

	// ChecksumV0Key, ChecksumV1Key and ChecksumV2Key are the keys used to
	// verify protocol version 6 checksummed documents of checksum type 0
	// (SipHash-2-4), 1 (SipHash-2-4-128) and 2 (SipHash-3-6-128). Use
	// PrepareChecksumKey to derive a key from arbitrary bytes.
	ChecksumV0Key, ChecksumV1Key, ChecksumV2Key *[16]byte
	// ChecksumPolicy selects how checksummed documents are verified; the
	// zero value is ChecksumVerifyIfAvailable.
	ChecksumPolicy ChecksumPolicy
	// ChecksumWarningHandler receives checksum warnings, such as decoding a
	// checksummed document without a matching key. nil prints them to
	// os.Stderr prefixed with "sereal: ".
	ChecksumWarningHandler func(msg string)

	// UndefDeadlyPolicy handles EXTEND 0xff: "undef" (the default, also ""),
	// "warn" (decode as undef and warn), or "die" (return ErrUndefDeadlyTag).
	// No compliant encoder emits this diagnostic tag.
	UndefDeadlyPolicy string
	// UndefDeadlyWarningHandler receives warnings for UndefDeadlyPolicy "warn".
	// nil writes them to os.Stderr, prefixed with "sereal: ".
	UndefDeadlyWarningHandler func(msg string)
	// MaxRecursionDepth is the deepest nesting of values accepted; 0 means
	// DefaultMaxRecursionDepth and a negative value disables the limit
	MaxRecursionDepth int

	// MaxUncompressedSize is the largest decompressed body accepted, in
	// bytes; 0 means DefaultMaxUncompressedSize and a negative value
	// disables the limit
	MaxUncompressedSize int

	remainingItems int  // aggregate entries the current header or body can still contain
	docVersion     byte // protocol version of the document being decoded
}

// DefaultMaxUncompressedSize is the default limit on the size of a
// decompressed document body
const DefaultMaxUncompressedSize = 1 << 30

// DefaultMaxRecursionDepth is the default limit on the nesting of decoded
// values, as in perl's Sereal::Decoder
const DefaultMaxRecursionDepth = 10000

// maxRecursionDepth returns the effective MaxRecursionDepth
func (d *Decoder) maxRecursionDepth() int {
	switch {
	case d.MaxRecursionDepth == 0:
		return DefaultMaxRecursionDepth
	case d.MaxRecursionDepth < 0:
		return math.MaxInt
	}
	return d.MaxRecursionDepth
}

// uncompressedLimit returns the effective decompressed size limit for the
// option value n; a negative result means no limit
func uncompressedLimit(n int) int {
	if n == 0 {
		return DefaultMaxUncompressedSize
	}
	return n
}

// decompressor decompresses a document body of at most limit bytes (no
// limit if negative)
type decompressor interface {
	decompress(d, b []byte, limit int) ([]byte, error)
}

// NewDecoder returns a decoder with default flags
func NewDecoder() *Decoder {
	return &Decoder{}
}

// Unmarshal decodes b into body with the default decoder
func Unmarshal(b []byte, body interface{}) error {
	decoder := &Decoder{}
	return decoder.UnmarshalHeaderBody(b, nil, body)
}

// UnmarshalHeader parses the Sereal-v2-encoded buffer b and stores the header data into the variable pointed to by vheader
func (d *Decoder) UnmarshalHeader(b []byte, vheader interface{}) (err error) {
	return d.UnmarshalHeaderBody(b, vheader, nil)
}

// Unmarshal parses the Sereal-encoded buffer b and stores the result in the value pointed to by vbody
func (d *Decoder) Unmarshal(b []byte, vbody interface{}) (err error) {
	return d.UnmarshalHeaderBody(b, nil, vbody)
}

func checkHeader(b []byte) (serealHeader, error) {
	header, err := readHeader(b)
	if err != nil {
		return header, err
	}

	if header.version < 1 || header.version > MaxProtocolVersion {
		return header, fmt.Errorf("document version '%d' not yet supported", header.version)
	}

	if header.hasChecksum && header.version < 6 {
		return header, ErrChecksumVersion
	}

	return header, nil
}

// documentDecompressor returns the decompressor for doctype, or nil for a raw
// document. Legacy (non-incremental) snappy is only valid in v1 documents and
// inside a checksum envelope, whose payload length delimits it.
func documentDecompressor(version byte, doctype documentType, hasChecksum bool) (decompressor, error) {
	var decomp decompressor

	switch doctype {
	case serealRaw:
		// nothing

	case serealSnappy:
		if version != 1 && !hasChecksum {
			return nil, ErrBadSnappy
		}
		decomp = SnappyCompressor{Incremental: false}

	case serealSnappyIncremental:
		decomp = SnappyCompressor{Incremental: true}

	case serealZlib:
		if version < 3 {
			return nil, ErrBadZlibV3
		}
		decomp = ZlibCompressor{}

	case serealZstd:
		if version < 4 {
			return nil, ErrBadZstdV4
		}
		decomp = ZstdCompressor{}

	default:
		return nil, fmt.Errorf("document type '%d' not yet supported", doctype)
	}

	return decomp, nil
}

// UnmarshalHeaderBody parses the Sereal-encoded buffer b extracts the header and body data into vheader and vbody, respectively
func (d *Decoder) UnmarshalHeaderBody(b []byte, vheader interface{}, vbody interface{}) (err error) {
	switch d.UndefDeadlyPolicy {
	case "", "undef", "warn", "die":
	default:
		return fmt.Errorf("invalid undef_deadly_policy %q; expected undef, warn, or die", d.UndefDeadlyPolicy)
	}
	defer func() {
		if r := recover(); r != nil {
			err = recoverError(r)
		}
	}()

	header, err := checkHeader(b)
	if err != nil {
		return err
	}

	// a panic skips the depth decrements, so start afresh
	d.depth, d.maxDepth = 0, d.maxRecursionDepth()

	if d.ChecksumPolicy.minimumType() >= 0 {
		if d.ChecksumV0Key == nil && d.ChecksumV1Key == nil && d.ChecksumV2Key == nil {
			return ErrChecksumKeyRequired
		}
		if !header.hasChecksum {
			return ErrChecksumRequired
		}
	}

	decomp, err := documentDecompressor(header.version, header.doctype, header.hasChecksum)
	if err != nil {
		return err
	}

	headerEnd := headerSize + header.suffixSize

	if headerEnd > len(b) || header.suffixSize < 0 {
		return ErrCorrupt{errBadOffset}
	}

	// the body is b[bodyStart:bodyEnd]; a checksum envelope bounds it to the
	// payload, which is authenticated before anything else is decoded
	bodyStart, bodyEnd := headerEnd, len(b)

	if header.hasChecksum {
		env, err := readChecksumEnvelope(b, headerEnd)
		if err != nil {
			return err
		}

		if err := d.applyChecksumPolicy(b, env); err != nil {
			return err
		}

		bodyStart, bodyEnd = env.payloadStart, env.payloadEnd
	}

	d.docVersion = header.version

	// an empty suffix is a zero length; it may be spelt as a padded varint
	if vheader != nil && header.suffixSize != header.suffixStart-headerSize {
		d.tracked = make(map[int]reflect.Value)
		defer func() { d.tracked = nil }()

		headerValue := reflect.ValueOf(vheader)
		if headerValue.Kind() != reflect.Ptr {
			return ErrHeaderPointer
		}

		// header offsets are relative to the suffix flags byte
		suffix := b[header.suffixStart:headerEnd]
		d.minOffset = 1
		d.remainingItems = len(suffix) - 1

		header.suffixFlags = suffix[0]
		if header.suffixFlags&1 == 1 {
			if ptr, ok := vheader.(*interface{}); ok && *ptr == nil {
				_, err = d.decode(suffix, 1, ptr)
			} else {
				_, err = d.decodeViaReflection(suffix, 1, headerValue.Elem())
			}
		}
	}

	if err == nil && vbody != nil {
		/* XXX instead of creating an uncompressed copy of the document,
		 *     it would be more flexible to use a sort of "Reader" interface */
		if decomp != nil {
			payload := b[bodyStart:bodyEnd]

			if header.hasChecksum {
				// the compression framing must end exactly at the payload end
				n, err := compressedPayloadLength(header.doctype, payload)
				if err != nil {
					return err
				}
				if n != len(payload) {
					return ErrChecksumPayloadLength
				}
			}

			decompBody, err := decomp.decompress(nil, payload, uncompressedLimit(d.MaxUncompressedSize))
			if err != nil {
				return err
			}

			// offsets in the body are relative to its start, so keep the
			// bytes before it in place
			newBody := make([]byte, 0, bodyStart+len(decompBody))
			newBody = append(newBody, b[:bodyStart]...)
			newBody = append(newBody, decompBody...)
			b = newBody
			bodyEnd = len(b)
		}

		d.tracked = make(map[int]reflect.Value)
		defer func() { d.tracked = nil }()

		bodyValue := reflect.ValueOf(vbody)
		if bodyValue.Kind() != reflect.Ptr {
			return ErrBodyPointer
		}

		d.remainingItems = bodyEnd - bodyStart
		if header.version == 1 {
			d.minOffset = bodyStart
			if ptr, ok := vbody.(*interface{}); ok && *ptr == nil {
				_, err = d.decode(b, bodyStart, ptr)
			} else {
				_, err = d.decodeViaReflection(b, bodyStart, bodyValue.Elem())
			}
		} else {
			// serealv2 documents have 1-based offsets :/
			var idx int
			body := b[bodyStart-1 : bodyEnd]
			root := 1
			if header.version >= 7 {
				prefix, err := declarationPrefixSize(body[1:])
				if err != nil {
					return err
				}
				root += prefix
			}
			// Offsets include the declaration bytes, but cannot point to them.
			d.minOffset = root
			if ptr, ok := vbody.(*interface{}); ok && *ptr == nil {
				idx, err = d.decode(body, root, ptr)
			} else {
				idx, err = d.decodeViaReflection(body, root, bodyValue.Elem())
			}

			if err == nil && header.hasChecksum && (decomp == nil || header.version >= 7) && idx != len(body) {
				err = ErrChecksumPayloadLength
			}
		}
	}

	return err
}

// recoverError converts a value recovered from a panic into an error:
// runtime errors and values that are neither errors nor strings are wrapped
// in ErrDecodePanic
func recoverError(r interface{}) error {
	switch t := r.(type) {
	case runtime.Error:
		return fmt.Errorf("%w: %w", ErrDecodePanic, t)
	case error:
		return t
	case string:
		return errors.New(t)
	}
	return fmt.Errorf("%w: %v", ErrDecodePanic, r)
}

// checksumKey returns the configured key for checksum type typ, or nil
func (d *Decoder) checksumKey(typ byte) *[16]byte {
	switch typ {
	case checksumSipHash24:
		return d.ChecksumV0Key
	case checksumSipHash24_128:
		return d.ChecksumV1Key
	case checksumSipHash36_128:
		return d.ChecksumV2Key
	}
	return nil
}

// applyChecksumPolicy decides, following perl's
// srl_process_checksum_envelope, whether the envelope env of b is verified,
// skipped with a warning, skipped silently or rejected
func (d *Decoder) applyChecksumPolicy(b []byte, env checksumEnvelope) error {
	policy := d.ChecksumPolicy

	switch policy {
	case ChecksumVerifyIfAvailable, ChecksumDie, ChecksumRequireKey, ChecksumRequireV2, ChecksumRequireV3, ChecksumIgnore, ChecksumIgnoreWarn:
	default:
		return fmt.Errorf("sereal: unknown checksum policy %d", policy)
	}

	minimumType := policy.minimumType()
	strict := policy == ChecksumDie || minimumType >= 0
	key := d.checksumKey(env.typ)
	hasKey := env.known && key != nil

	if strict && !env.known {
		return ErrChecksumUnknownType
	}

	if int(env.typ) < minimumType {
		return ErrChecksumTypeTooWeak
	}

	if strict && !hasKey {
		return ErrChecksumKeyMissing
	}

	verify := hasKey && (policy == ChecksumVerifyIfAvailable || strict)

	if policy == ChecksumIgnoreWarn {
		d.warn(checksumWarnIgnored)
	} else if policy == ChecksumVerifyIfAvailable && !hasKey {
		d.warn(checksumWarnNoKey)
	}

	if verify && !checksumMatches(b, env, key) {
		return ErrChecksumMismatch
	}

	return nil
}

// warn passes msg to the ChecksumWarningHandler, or prints it to os.Stderr
func (d *Decoder) warn(msg string) {
	if d.ChecksumWarningHandler != nil {
		d.ChecksumWarningHandler(msg)
		return
	}
	fmt.Fprintln(os.Stderr, "sereal: "+msg)
}

/****************************************************************
 * Decode document of unknown structure (i.e. without reflection)
 ****************************************************************/
func (d *Decoder) decode(by []byte, idx int, ptr *interface{}) (int, error) {
	// no defer: decodeValue has too many returns for an open-coded one
	if d.depth >= d.maxDepth {
		return 0, ErrMaxRecursionLimit
	}
	d.depth++
	idx, err := d.decodeValue(by, idx, ptr)
	d.depth--
	return idx, err
}

func (d *Decoder) decodeValue(by []byte, idx int, ptr *interface{}) (int, error) {
	if idx < 0 || idx >= len(by) {
		return 0, ErrTruncated
	}

	tag := by[idx]

	// skip over any padding bytes
	for tag == typePAD || tag == typePAD|trackFlag {
		idx++
		if idx >= len(by) {
			return 0, ErrTruncated
		}

		tag = by[idx]
	}

	trackme := (tag & trackFlag) == trackFlag
	if trackme {
		tag &^= trackFlag
		d.tracked[idx] = reflect.ValueOf(ptr)
	}

	//fmt.Printf("start decode: tag %d (0x%x) at %d\n", int(tag), int(tag), idx)
	idx++

	var err error
	switch {
	case tag < typeVARINT:
		*ptr = d.decodeInt(tag)

	case tag == typeVARINT:
		var val int
		if val, idx, err = d.decodeVarint(by, idx); err != nil {
			return 0, err
		}
		if val < 0 {
			*ptr = uint(val)
		} else {
			*ptr = val
		}

	case tag == typeZIGZAG:
		*ptr, idx, err = d.decodeZigzag(by, idx)

	case tag == typeNEG_VARINT:
		var val int
		if val, idx, err = d.decodeNegVarint(by, idx); err != nil {
			return 0, err
		}
		*ptr = val

	case tag == typeEXTEND:
		var val interface{}
		if val, idx, err = d.decodeExtend(by, idx); err != nil {
			return 0, err
		}
		*ptr = val

	case tag == typeFLOAT:
		*ptr, idx, err = d.decodeFloat(by, idx)

	case tag == typeFLOAT128:
		*ptr, idx, err = d.decodeFloat128(by, idx)

	case tag == typeDOUBLE:
		*ptr, idx, err = d.decodeDouble(by, idx)

	case tag == typeLONG_DOUBLE && d.docVersion >= 7:
		return 0, ErrUnsupportedLongDouble

	case tag == typeTRUE:
		*ptr = true

	case tag == typeFALSE:
		*ptr = false

	case tag == typeYES && d.docVersion >= 5:
		if d.PerlCompat {
			*ptr = &PerlYes{}
		} else {
			*ptr = true
		}

	case tag == typeNO && d.docVersion >= 5:
		if d.PerlCompat {
			*ptr = &PerlNo{}
		} else {
			*ptr = false
		}

	case tag == typeHASH:
		// see commends at top of the function
		var ln, sz int
		ln, sz, err = varintdecode(by[idx:])
		if err != nil {
			return 0, err
		}
		idx, err = d.decodeHash(by, idx+sz, ln, ptr, false)

	case tag >= typeHASHREF_0 && tag < typeHASHREF_0+16:
		idx, err = d.decodeHash(by, idx, int(tag&0x0f), ptr, d.PerlCompat)
		if err != nil {
			return 0, err
		}

	case tag == typeARRAY:
		// see commends at top of the function
		var ln, sz int
		ln, sz, err = varintdecode(by[idx:])
		if err != nil {
			return 0, err
		}
		idx, err = d.decodeArray(by, idx+sz, ln, ptr, false)
		if err != nil {
			return 0, err
		}

	case tag >= typeARRAYREF_0 && tag < typeARRAYREF_0+16:
		idx, err = d.decodeArray(by, idx, int(tag&0x0f), ptr, d.PerlCompat)
		if err != nil {
			return 0, err
		}

	case tag == typeSTR_UTF8:
		var val []byte
		var ln, sz int
		ln, sz, err = varintdecode(by[idx:])
		if err != nil {
			return 0, err
		}
		if val, idx, err = d.decodeBinary(by, idx+sz, ln, false); err != nil {
			return 0, err
		}
		*ptr = string(val)

	case tag == typeBINARY:
		var ln, sz int
		ln, sz, err = varintdecode(by[idx:])
		if err != nil {
			return 0, err
		}
		*ptr, idx, err = d.decodeBinary(by, idx+sz, ln, true)
		if err != nil {
			return 0, err
		}

	case tag >= typeSHORT_BINARY_0 && tag < typeSHORT_BINARY_0+32:
		*ptr, idx, err = d.decodeBinary(by, idx, int(tag&0x1f), true)
		if err != nil {
			return 0, err
		}

	case tag == typeUNDEF, tag == typeCANONICAL_UNDEF && d.docVersion >= 3:
		if d.PerlCompat && tag == typeCANONICAL_UNDEF {
			*ptr = perlCanonicalUndef
		} else if d.PerlCompat {
			*ptr = &PerlUndef{}
		} else {
			*ptr = nil
		}

	case tag == typeCOPY:
		var offs int
		offs, idx, err = d.copyTarget(by, idx)
		if err != nil {
			return 0, err
		}
		_, err = d.decode(by, offs, ptr)

	case tag == typeREFN:
		if d.PerlCompat {
			var iface interface{}
			*ptr = &iface

			if idx, err = d.decode(by, idx, &iface); !trackme && err == nil {
				// if REFN is not tracked, build a pointer to concrete type
				// otherwise let ptr be pointer to something (i.e. *interface{})
				riface := reflect.ValueOf(iface)

				// reflect.New create value of type *riface.Type())
				val := reflect.New(riface.Type())
				val.Elem().Set(riface)
				*ptr = val.Interface()
			}
		} else {
			idx, err = d.decode(by, idx, ptr)
		}

	case tag == typeREFP:
		var val reflect.Value
		if val, idx, err = d.decodeREFP(by, idx); err == nil {
			*ptr = val.Interface()
		}

	case tag == typeALIAS:
		var val reflect.Value
		if val, idx, err = d.decodeALIAS(by, idx); err == nil {
			*ptr = val.Interface()
		}

	case tag == typeWEAKEN:
		if d.PerlCompat {
			pweak := PerlWeakRef{}
			*ptr = &pweak
			idx, err = d.decode(by, idx, &pweak.Reference)
		} else {
			idx, err = d.decode(by, idx, ptr)
		}

	case tag == typeREGEXP:
		*ptr, idx, err = d.decodeRegexp(by, idx)

	case tag == typeOBJECT, tag == typeOBJECTV:
		rvPtr := reflect.ValueOf(ptr)
		idx, err = d.decodeObjectViaReflection(by, idx, rvPtr.Elem(), tag == typeOBJECTV)

	case tag == typeOBJECT_FREEZE, tag == typeOBJECTV_FREEZE:
		rvPtr := reflect.ValueOf(ptr)
		idx, err = d.decodeObjectFreezeViaReflection(by, idx, rvPtr.Elem(), tag == typeOBJECTV_FREEZE)

	default:
		return 0, fmt.Errorf("unknown tag byte: %d (0x%x)", int(tag), int(tag))
	}

	//fmt.Printf("stop decode: tag %d (0x%x)\n", int(tag), int(tag))
	return idx, err
}

// badOffset reports whether a back-reference offset found in the tag at
// tagIdx does not point into the part of the document decoded before it
func (d *Decoder) badOffset(offs, tagIdx int) bool {
	return offs < d.minOffset || offs >= tagIdx
}

func (d *Decoder) copyTarget(by []byte, idx int) (int, int, error) {
	offs, sz, err := varintdecode(by[idx:])
	if err != nil {
		return 0, 0, err
	}
	if d.badOffset(offs, idx-1) {
		return 0, 0, ErrCorrupt{errBadOffset}
	}
	if !isShallowStringish(by[offs] &^ trackFlag) {
		return 0, 0, ErrCorrupt{errCopyTarget}
	}
	return offs, idx + sz, nil
}

func (d *Decoder) decodeInt(tag byte) int {
	if (tag & 0x10) == 0x10 {
		return int(tag) - 32 // negative number
	}
	return int(tag)
}

func (d *Decoder) decodeVarint(by []byte, idx int) (int, int, error) {
	i, sz, err := varintdecode(by[idx:])
	return i, idx + sz, err
}

func (d *Decoder) decodeZigzag(by []byte, idx int) (int, int, error) {
	i, sz, err := varintdecode(by[idx:])
	value := int(uint(i)>>1) ^ -(i & 1)
	return value, idx + sz, err
}

// decodeNegVarint decodes the magnitude following a NEG_VARINT tag
// (protocol version 6): the value is minus the magnitude, which must be in
// 1..2^63
func (d *Decoder) decodeNegVarint(by []byte, idx int) (int, int, error) {
	if d.docVersion < 6 {
		return 0, 0, ErrCorrupt{errNegVarintVersion}
	}

	n, sz, err := varintdecode(by[idx:])
	if err != nil {
		return 0, 0, err
	}

	m := uint64(n)
	if m == 0 || m > 1<<63 {
		return 0, 0, ErrCorrupt{errBadNegVarint}
	}

	// m == 2^63 wraps to math.MinInt64, which is the intended value
	return int(-int64(m)), idx + sz, nil
}

// decodeExtend reads value tags. The body reader handles declarations before
// decoding the root value.
func (d *Decoder) decodeExtend(by []byte, idx int) (interface{}, int, error) {
	if d.docVersion < 6 {
		return nil, 0, ErrCorrupt{errExtendVersion}
	}

	if idx >= len(by) {
		return nil, 0, ErrTruncated
	}

	id := by[idx]
	idx++

	switch id {
	case extDECLARE:
		if d.docVersion >= 7 {
			return nil, 0, ErrCorrupt{errMisplacedDeclaration}
		}
	case extUNDEF_DEADLY:
		if d.UndefDeadlyPolicy == "die" {
			return nil, 0, ErrUndefDeadlyTag
		}
		if d.UndefDeadlyPolicy == "warn" {
			const message = "encountered UNDEF_DEADLY extended tag"
			if d.UndefDeadlyWarningHandler != nil {
				d.UndefDeadlyWarningHandler(message)
			} else {
				fmt.Fprintln(os.Stderr, "sereal:", message)
			}
		}
		if d.PerlCompat {
			return &PerlUndef{}, idx, nil
		}
		return nil, idx, nil
	case extVSTRING_BINARY, extVSTRING_UTF8:
		return d.decodeVString(by, idx, id == extVSTRING_UTF8)
	}

	return nil, 0, ErrCorrupt{errUnknownExtend}
}

// declarationPrefixSize checks the v7 body prefix without interpreting native
// float bytes. Go has no native LONG_DOUBLE value type.
func declarationPrefixSize(body []byte) (int, error) {
	if len(body) < 2 || body[0] != typeEXTEND || body[1] != extDECLARE {
		return 0, nil
	}
	length, size := binary.Uvarint(body[2:])
	if size <= 0 || length > uint64(len(body)-2-size) {
		return 0, ErrCorrupt{errBadDeclaration}
	}
	start := 2 + size
	end := start + int(length)
	kind, size := binary.Uvarint(body[start:end])
	if size <= 0 || kind != 1 || end-start-size != 2 {
		return 0, ErrCorrupt{errBadDeclaration}
	}
	format, nativeSize := body[end-2]&0x7f, body[end-1]
	if format < 1 || format > 4 {
		return 0, ErrUnsupportedLongDouble
	}
	if nativeSize == 0 {
		return 0, ErrCorrupt{errBadDeclaration}
	}
	if len(body)-end >= 2 && body[end] == typeEXTEND && body[end+1] == extDECLARE {
		return 0, ErrCorrupt{errBadDeclaration}
	}
	return end, nil
}

// decodeVString decodes <len varint> <spelling> of an EXTEND VSTRING; the
// id (isUTF8) must match the encoding perl derives from the spelling
func (d *Decoder) decodeVString(by []byte, idx int, isUTF8 bool) (*PerlVString, int, error) {
	if idx >= len(by) {
		return nil, 0, ErrTruncated
	}

	ln, sz, err := varintdecode(by[idx:])
	if err != nil {
		return nil, 0, err
	}
	idx += sz

	if ln < 0 || ln > len(by)-idx {
		return nil, 0, ErrTruncated
	}

	if ln == 0 {
		return nil, 0, ErrCorrupt{errBadVString}
	}

	spelling := by[idx : idx+ln]
	utf8, ok := parseVString(spelling)
	if !ok {
		return nil, 0, ErrCorrupt{errBadVString}
	}
	if utf8 != isUTF8 {
		return nil, 0, ErrCorrupt{errVStringEncoding}
	}

	return &PerlVString{Spelling: string(spelling)}, idx + ln, nil
}

func (d *Decoder) decodeFloat(by []byte, idx int) (float32, int, error) {
	if idx+3 >= len(by) {
		return 0, 0, ErrTruncated
	}

	bits := uint32(by[idx]) | uint32(by[idx+1])<<8 | uint32(by[idx+2])<<16 | uint32(by[idx+3])<<24
	return math.Float32frombits(bits), idx + 4, nil
}

func (d *Decoder) decodeFloat128(by []byte, idx int) (*Float128, int, error) {
	if d.docVersion < 5 {
		return nil, 0, ErrFloat128Version
	}
	if idx+15 >= len(by) {
		return nil, 0, ErrTruncated
	}

	res := Float128{}
	copy(res.Bytes[:], by[idx:idx+16])
	return &res, idx + 16, nil
}

func (d *Decoder) decodeDouble(by []byte, idx int) (float64, int, error) {
	if idx+7 >= len(by) {
		return 0, 0, ErrTruncated
	}

	bits := uint64(by[idx]) | uint64(by[idx+1])<<8 | uint64(by[idx+2])<<16 | uint64(by[idx+3])<<24 | uint64(by[idx+4])<<32 | uint64(by[idx+5])<<40 | uint64(by[idx+6])<<48 | uint64(by[idx+7])<<56
	return math.Float64frombits(bits), idx + 8, nil
}

// Each array element, hash key and hash value has its own tag byte. Charge
// the whole count before allocation so nested containers cannot each claim
// the same remaining bytes.
func (d *Decoder) reserveItems(count, itemsPerEntry, bytesLeft int) bool {
	if count > min(bytesLeft, d.remainingItems)/itemsPerEntry {
		return false
	}
	d.remainingItems -= count * itemsPerEntry
	return true
}

func (d *Decoder) decodeHash(by []byte, idx int, ln int, ptr *interface{}, isRef bool) (int, error) {
	if ln < 0 || ln > math.MaxInt32 {
		return 0, ErrCorrupt{errBadHashSize}
	}

	if !d.reserveItems(ln, 2, len(by)-idx) {
		return 0, ErrTruncated
	}

	hash := make(map[string]interface{}, ln)

	if isRef {
		*ptr = &hash
	} else {
		*ptr = hash
	}

	var err error
	for i := 0; i < ln; i++ {
		var key []byte
		key, idx, err = d.decodeStringish(by, idx)
		if err != nil {
			return 0, err
		}

		var value interface{}
		idx, err = d.decode(by, idx, &value)
		if err != nil {
			return 0, err
		}

		hash[string(key)] = value
	}

	return idx, nil
}

func (d *Decoder) decodeArray(by []byte, idx int, ln int, ptr *interface{}, isRef bool) (int, error) {
	if ln < 0 || ln > math.MaxInt32 {
		return 0, ErrCorrupt{errBadSliceSize}
	}

	if !d.reserveItems(ln, 1, len(by)-idx) {
		return 0, ErrTruncated
	}

	var slice []interface{}

	if ln == 0 {
		// FIXME this is not optimal
		slice = make([]interface{}, 0, 1)
	} else {
		slice = make([]interface{}, ln)
	}

	if isRef {
		*ptr = &slice
	} else {
		*ptr = slice
	}

	var err error
	for i := 0; i < ln; i++ {
		idx, err = d.decode(by, idx, &slice[i])
		if err != nil {
			return 0, err
		}
	}

	return idx, nil
}

func (d *Decoder) decodeBinary(by []byte, idx int, ln int, makeCopy bool) ([]byte, int, error) {
	if ln < 0 || ln > math.MaxInt32 {
		return nil, 0, ErrCorrupt{errBadStringSize}
	}
	if idx+ln > len(by) {
		return nil, 0, ErrTruncated
	}

	if makeCopy {
		res := make([]byte, ln)
		copy(res, by[idx:idx+ln])
		return res, idx + ln, nil
	}

	return by[idx : idx+ln], idx + ln, nil
}

// decodeStringish() return slice of by, i.e. not a copy
func (d *Decoder) decodeStringish(by []byte, idx int) ([]byte, int, error) {
	if idx < 0 || idx >= len(by) {
		return nil, 0, ErrTruncated
	}

	//TODO trackme

	tag := by[idx]
	for tag == typePAD || tag == typePAD|trackFlag {
		idx++
		if idx >= len(by) {
			return nil, 0, ErrTruncated
		}

		tag = by[idx]
	}

	tag &^= trackFlag
	idx++

	//fmt.Printf("decodeStringish: tag %d (0x%x) at %d\n", int(tag), int(tag), idx)

	var res []byte
	switch {
	case tag == typeBINARY, tag == typeSTR_UTF8:
		ln, sz, err := varintdecode(by[idx:])
		if err != nil {
			return nil, 0, err
		}
		idx += sz

		if ln < 0 || ln > math.MaxInt32 {
			return nil, 0, ErrCorrupt{errBadStringSize}
		} else if idx+ln > len(by) {
			return nil, 0, ErrTruncated
		}

		res = by[idx : idx+ln]
		idx += ln

	case tag >= typeSHORT_BINARY_0 && tag < typeSHORT_BINARY_0+32:
		ln := int(tag & 0x1F) // get length from tag
		if idx+ln > len(by) {
			return nil, 0, ErrTruncated
		}

		res = by[idx : idx+ln]
		idx += ln

	case tag == typeCOPY:
		var offs int
		var err error
		offs, idx, err = d.copyTarget(by, idx)
		if err != nil {
			return nil, 0, err
		}
		res, _, err = d.decodeStringish(by, offs)
		if err != nil {
			return nil, 0, err
		}

	default:
		return nil, 0, fmt.Errorf("expect stringish at offset %d but got %d (0x%x)", idx, int(tag), int(tag))
	}

	//fmt.Printf("decodeStringish res: %s at %d\n", string(res), idx)
	return res, idx, nil
}

func (d *Decoder) decodeRegexp(by []byte, idx int) (*PerlRegexp, int, error) {
	var err error
	var pattern []byte
	if pattern, idx, err = d.decodeStringish(by, idx); err != nil {
		return nil, 0, err
	}

	var modifiers []byte
	if modifiers, idx, err = d.decodeStringish(by, idx); err != nil {
		return nil, 0, err
	}

	// TODO perhaps, copy values
	return &PerlRegexp{pattern, modifiers}, idx, nil
}

/********************************************************************
 * Decode document with predefined structure (have to use reflection)
 ********************************************************************/
func (d *Decoder) decodeViaReflection(by []byte, idx int, ptr reflect.Value) (int, error) {
	if d.depth >= d.maxDepth {
		return 0, ErrMaxRecursionLimit
	}
	d.depth++
	idx, err := d.decodeValueViaReflection(by, idx, ptr)
	d.depth--
	return idx, err
}

func (d *Decoder) decodeValueViaReflection(by []byte, idx int, ptr reflect.Value) (int, error) {
	if idx < 0 || idx >= len(by) {
		return 0, ErrTruncated
	}

	ptrKind := ptr.Kind()

	// at this point structure of decoding document is uknown, make a shortcut
	if ptrKind == reflect.Interface && ptr.IsNil() {
		var iface interface{}
		var err error
		idx, err = d.decode(by, idx, &iface)
		if iface != nil {
			ptr.Set(reflect.ValueOf(iface))
		}
		return idx, err
	}

	tag := by[idx]
	for tag == typePAD || tag == typePAD|trackFlag {
		idx++
		if idx >= len(by) {
			return 0, ErrTruncated
		}

		tag = by[idx]
	}

	if (tag & trackFlag) == trackFlag {
		tag &^= trackFlag
		d.tracked[idx] = ptr
	}

	//fmt.Printf("start decodeViaReflection: tag %d (0x%x) at %d\n", int(tag), int(tag), idx)
	idx++

	var err error
	switch {
	case tag < typeVARINT:
		setInt(ptr, d.decodeInt(tag))

	case tag == typeVARINT:
		var val int
		val, idx, err = d.decodeVarint(by, idx)
		if err != nil {
			return 0, err
		}
		setInt(ptr, val)

	case tag == typeZIGZAG:
		var val int
		val, idx, err = d.decodeZigzag(by, idx)
		if err != nil {
			return 0, err
		}
		setInt(ptr, val)

	case tag == typeNEG_VARINT:
		var val int
		if val, idx, err = d.decodeNegVarint(by, idx); err != nil {
			return 0, err
		}
		setInt(ptr, val)

	case tag == typeEXTEND:
		var val interface{}
		if val, idx, err = d.decodeExtend(by, idx); err != nil {
			return 0, err
		}
		if vstring, ok := val.(*PerlVString); ok {
			if err = setVString(ptr, vstring); err != nil {
				return 0, err
			}
		} else {
			d.setUndef(ptr, false)
		}

	case tag == typeFLOAT:
		var val float32
		if val, idx, err = d.decodeFloat(by, idx); err != nil {
			return 0, err
		}
		ptr.SetFloat(float64(val))

	case tag == typeDOUBLE:
		var val float64
		if val, idx, err = d.decodeDouble(by, idx); err != nil {
			return 0, err
		}
		ptr.SetFloat(val)

	case tag == typeLONG_DOUBLE && d.docVersion >= 7:
		return 0, ErrUnsupportedLongDouble

	case tag == typeFLOAT128:
		var val *Float128
		if val, idx, err = d.decodeFloat128(by, idx); err != nil {
			return 0, err
		}

		ptr.Set(reflect.ValueOf(val))

	case tag == typeTRUE, tag == typeFALSE:
		ptr.SetBool(tag == typeTRUE)

	case (tag == typeNO || tag == typeYES) && d.docVersion >= 5:
		if d.PerlCompat {
			if tag == typeYES {
				ptr.Set(reflect.ValueOf(&PerlYes{}))
			} else {
				ptr.Set(reflect.ValueOf(&PerlNo{}))
			}
		} else {
			ptr.SetBool(tag == typeYES)
		}

	case tag == typeBINARY:
		var val []byte
		var ln, sz int
		ln, sz, err = varintdecode(by[idx:])
		if err != nil {
			return 0, err
		}
		if val, idx, err = d.decodeBinary(by, idx+sz, ln, false); err != nil {
			return 0, err
		}
		setBinary(ptr, val)

	case tag >= typeSHORT_BINARY_0 && tag < typeSHORT_BINARY_0+32:
		var val []byte
		if val, idx, err = d.decodeBinary(by, idx, int(tag&0x1f), false); err != nil {
			return 0, err
		}
		setBinary(ptr, val)

	case tag == typeSTR_UTF8:
		var val []byte
		var ln, sz int
		ln, sz, err = varintdecode(by[idx:])
		if err != nil {
			return 0, err
		}
		if val, idx, err = d.decodeBinary(by, idx+sz, ln, false); err != nil {
			return 0, err
		}
		ptr.SetString(string(val))

	case tag == typeHASH:
		var ln, sz int
		ln, sz, err = varintdecode(by[idx:])
		if err != nil {
			return 0, err
		}
		idx, err = d.decodeHashViaReflection(by, idx+sz, ln, ptr)

	case tag >= typeHASHREF_0 && tag < typeHASHREF_0+16:
		idx, err = d.decodeHashViaReflection(by, idx, int(tag&0x0f), ptr)

	case tag == typeARRAY:
		var ln, sz int
		ln, sz, err = varintdecode(by[idx:])
		if err != nil {
			return 0, err
		}
		idx, err = d.decodeArrayViaReflection(by, idx+sz, ln, ptr)

	case tag >= typeARRAYREF_0 && tag < typeARRAYREF_0+16:
		idx, err = d.decodeArrayViaReflection(by, idx, int(tag&0x0f), ptr)

	case tag == typeUNDEF, tag == typeCANONICAL_UNDEF && d.docVersion >= 3:
		d.setUndef(ptr, tag == typeCANONICAL_UNDEF)

	case tag == typeCOPY:
		var offs int
		offs, idx, err = d.copyTarget(by, idx)
		if err != nil {
			return 0, err
		}
		_, err = d.decodeViaReflection(by, offs, ptr)

	case tag == typeREFN:
		idx, err = d.decodeViaReflection(by, idx, ptr)

	case tag == typeREFP:
		var val reflect.Value
		if val, idx, err = d.decodeREFP(by, idx); err != nil {
			return 0, err

		}
		if ptr.Kind() == reflect.Ptr {
			ptr.Set(val)
		} else {
			ptr.Set(val.Elem())
		}

	case tag == typeALIAS:
		var val reflect.Value
		if val, idx, err = d.decodeALIAS(by, idx); err != nil {
			return 0, err

		}
		ptr.Set(val.Elem())

	case tag == typeWEAKEN:
		if d.PerlCompat {
			pweak := PerlWeakRef{}
			ptr.Set(reflect.ValueOf(&pweak))
			idx, err = d.decode(by, idx, &pweak.Reference)
		} else {
			idx, err = d.decodeViaReflection(by, idx, ptr)
		}

	case tag == typeREGEXP:
		var pregexp *PerlRegexp
		if pregexp, idx, err = d.decodeRegexp(by, idx); err != nil {
			return 0, err
		}
		ptr.Set(reflect.ValueOf(pregexp))

	case tag == typeOBJECT, tag == typeOBJECTV:
		idx, err = d.decodeObjectViaReflection(by, idx, ptr, tag == typeOBJECTV)

	case tag == typeOBJECT_FREEZE, tag == typeOBJECTV_FREEZE:
		idx, err = d.decodeObjectFreezeViaReflection(by, idx, ptr, tag == typeOBJECTV_FREEZE)

	default:
		return 0, fmt.Errorf("unknown tag byte: %d (0x%x)", int(tag), int(tag))
	}

	return idx, err
}

func (d *Decoder) decodeArrayViaReflection(by []byte, idx int, ln int, ptr reflect.Value) (int, error) {
	if ln < 0 || ln > math.MaxInt32 {
		return 0, ErrCorrupt{errBadSliceSize}
	}

	if !d.reserveItems(ln, 1, len(by)-idx) {
		return 0, ErrTruncated
	}

	switch ptr.Kind() {
	case reflect.Slice:
		if ptr.IsNil() || ptr.Len() == 0 {
			ptr.Set(reflect.MakeSlice(ptr.Type(), ln, ln))
		}

	case reflect.Array:
		// do nothing

	default:
		return 0, &reflect.ValueError{Method: "sereal.decodeArrayViaReflection", Kind: ptr.Kind()}
	}

	var err error
	ptrLen := ptr.Len()

	for i := 0; i < ln; i++ {
		if i < ptrLen {
			idx, err = d.decodeViaReflection(by, idx, ptr.Index(i))
		} else {
			// we went outside of array length, so ignore folowwing content
			var iface interface{}
			idx, err = d.decode(by, idx, &iface) // TODO make this process to be efficient
		}

		if err != nil {
			return 0, err
		}
	}

	return idx, nil
}

func (d *Decoder) decodeHashViaReflection(by []byte, idx int, ln int, ptr reflect.Value) (int, error) {
	if ln < 0 || ln > math.MaxInt32 {
		return 0, ErrCorrupt{errBadHashSize}
	}

	if !d.reserveItems(ln, 2, len(by)-idx) {
		return 0, ErrTruncated
	}

	for ptr.Kind() == reflect.Ptr {
		if ptr.IsNil() {
			ptr.Set(reflect.New(ptr.Type().Elem()))
		}
		ptr = ptr.Elem()
	}

	switch ptr.Kind() {
	case reflect.Map:
		if ptr.IsNil() {
			ptr.Set(reflect.MakeMap(ptr.Type()))
		}

		var err error
		for i := 0; i < ln; i++ {
			var key []byte
			key, idx, err = d.decodeStringish(by, idx)
			if err != nil {
				return 0, err
			}

			keyValue := reflect.ValueOf(string(key))
			if value := ptr.MapIndex(keyValue); value.IsValid() {
				// strkey exists in map, replace its content but respect structure
				idx, err = d.decodeViaReflection(by, idx, value)
			} else {
				// there is no strkey in map, crete a new one
				riface := reflect.New(ptr.Type().Elem())
				idx, err = d.decodeViaReflection(by, idx, riface.Elem())
				if err != nil {
					return 0, err
				}

				ptr.SetMapIndex(keyValue, riface.Elem())
			}

			if err != nil {
				return 0, err
			}
		}

	case reflect.Struct:
		tags := d.tcache.Get(ptr)
		var err error
		for i := 0; i < ln; i++ {
			var key []byte
			key, idx, err = d.decodeStringish(by, idx)
			if err != nil {
				return 0, err
			}

			var fld int
			var found bool

			if tags == nil {
				// do nothing
			} else if fld, found = tags[string(key)]; found {
				idx, err = d.decodeViaReflection(by, idx, ptr.Field(fld))
			} else if fld, found = tags[strings.Title(string(key))]; found {
				idx, err = d.decodeViaReflection(by, idx, ptr.Field(fld))
			}

			if !found {
				// struct doesn't contain field with strkey name
				var iface interface{}
				idx, err = d.decode(by, idx, &iface) // TODO make this process to be efficient
			}

			if err != nil {
				return 0, err
			}
		}

	default:
		return 0, &reflect.ValueError{Method: "sereal.decodeHashViaReflection", Kind: ptr.Kind()}
	}

	return idx, nil
}

func (d *Decoder) decodeREFP(by []byte, idx int) (reflect.Value, int, error) {
	offs, sz, err := varintdecode(by[idx:])
	if err != nil {
		var res reflect.Value
		return res, 0, err
	}
	if d.badOffset(offs, idx-1) {
		var res reflect.Value
		return res, 0, ErrCorrupt{errBadOffset}
	}
	idx += sz

	rv, ok := d.tracked[offs]
	if !ok {
		var res reflect.Value
		var corrupt ErrCorrupt
		corrupt.Err = errUntrackedOffsetREFP
		return res, 0, corrupt
	}

	var res reflect.Value
	if rv.Kind() == reflect.Ptr && rv.Elem().Kind() == reflect.Interface {
		// rv contains *interface{},
		// i.e. it was saved in decode() path
		// rv.Elem() will be an interface
		// rv.Elem().Elem() should be the data inside interface

		rvData := rv.Elem().Elem()
		if d.DisableReferentialIntegrity {
			res = rvData
		} else {
			res = reflect.New(rvData.Type())
			res.Elem().Set(rvData)
		}
	} else {
		// rv contains original value
		// i.e. it was saved in decodeViaReflection() path
		res = rv.Addr()
	}

	return res, idx, nil
}

func (d *Decoder) decodeALIAS(by []byte, idx int) (reflect.Value, int, error) {
	offs, sz, err := varintdecode(by[idx:])
	if err != nil {
		var res reflect.Value
		return res, 0, err
	}
	if d.badOffset(offs, idx-1) {
		var res reflect.Value
		return res, 0, ErrCorrupt{errBadOffset}
	}
	idx += sz

	rv, ok := d.tracked[offs]
	if !ok {
		var res reflect.Value
		var corrupt ErrCorrupt
		corrupt.Err = errUntrackedOffsetAlias
		return res, 0, corrupt
	}

	var res reflect.Value
	if rv.Kind() == reflect.Ptr && rv.Elem().Kind() == reflect.Interface {
		// rv contains *interface{},
		// i.e. it was saved in decode() path
		// rv.Elem() will be an interface
		// rv.Elem().Elem() should be the data inside interface

		res = rv.Elem()
	} else {
		// rv contains original value
		// i.e. it was saved in decodeViaReflection() path
		res = reflect.New(rv.Type())
		res.Elem().Set(rv)
	}

	return res, idx, nil
}

func (d *Decoder) decodeObjectViaReflection(by []byte, idx int, ptr reflect.Value, isObjectV bool) (int, error) {
	var err error
	var className []byte

	if !isObjectV {
		// typeOBJECT
		className, idx, err = d.decodeStringish(by, idx)
	} else {
		// typeOBJECTV
		var offs, sz int
		offs, sz, err = varintdecode(by[idx:])
		if err != nil {
			return 0, err
		}
		if d.badOffset(offs, idx-1) {
			return 0, ErrCorrupt{errBadOffset}
		}
		idx += sz
		className, _, err = d.decodeStringish(by, offs)
	}

	if err != nil {
		return 0, err
	}

	if d.PerlCompat {
		pobj := PerlObject{Class: string(className)}
		ptr.Set(reflect.ValueOf(&pobj))
		idx, err = d.decode(by, idx, &pobj.Reference)
	} else {
		// FIXME: stuff className somewhere if map/struct?
		idx, err = d.decodeViaReflection(by, idx, ptr)
	}

	return idx, err
}
func (d *Decoder) decodeObjectFreezeViaReflection(by []byte, idx int, ptr reflect.Value, isObjectV bool) (int, error) {
	var err error
	var className, classData []byte

	if !isObjectV {
		// typeOBJECT_FREEZE
		className, idx, err = d.decodeStringish(by, idx)
		if err != nil {
			return 0, err
		}
	} else {
		// typeOBJECTV_FREEZE
		offs, sz, err := varintdecode(by[idx:])
		if err != nil {
			return 0, err
		}
		if d.badOffset(offs, idx-1) {
			return 0, ErrCorrupt{errBadOffset}
		}
		idx += sz
		className, _, err = d.decodeStringish(by, offs)
		if err != nil {
			return 0, err
		}
	}

	if err != nil {
		return 0, err
	}

	if idx+1 >= len(by) {
		return 0, ErrTruncated
	}

	if by[idx] != typeREFN || by[idx+1] != typeARRAY {
		return 0, ErrCorrupt{errFreezeNotRefnArray}
	}

	var iface interface{}
	if idx, err = d.decode(by, idx, &iface); err != nil {
		return 0, err
	}

	wrapper, ok := iface.([]interface{})
	if !ok {
		return 0, ErrCorrupt{errFreezeNotArray}
	}

	if len(wrapper) != 1 {
		return 0, ErrCorrupt{errFreezeMultipleElts}
	}

	// Expecting a single item in the array ref
	if classData, ok = wrapper[0].([]byte); !ok {
		return 0, ErrCorrupt{errFreezeNotByteSlice}
	}

	strClassName := string(className)

	if d.PerlCompat {
		ptr.Set(reflect.ValueOf(&PerlFreeze{strClassName, classData}))
	} else {
		if obj, ok := findUnmarshaler(ptr); ok {

			if err := obj.UnmarshalBinary(classData); err != nil {
				return 0, err
			}
		} else {
			switch {
			case ptr.Kind() == reflect.Interface && ptr.IsNil():
				// do we have a registered handler for this type?
				concreteClass, ok := d.getUnmarshalerType(strClassName)

				if ok {
					rzero := instantiateZero(concreteClass)
					obj, ok := findUnmarshaler(rzero)

					if !ok {
						// only things that have an unmarshaler should have been put into the map
						panic(fmt.Sprintf("unable to find unmarshaler for %s", rzero))
					}

					if err := obj.UnmarshalBinary(classData); err != nil {
						return 0, err
					}
					ptr.Set(reflect.ValueOf(obj))
				} else {
					ptr.Set(reflect.ValueOf(&PerlFreeze{strClassName, classData}))
				}

			case ptr.Kind() == reflect.Slice && ptr.Type().Elem().Kind() == reflect.Uint8 && ptr.IsNil():
				ptr.Set(reflect.ValueOf(classData))

			default:
				return 0, fmt.Errorf("can't unpack FROZEN object into %v", ptr.Type())
			}
		}
	}

	return idx, err
}

func (d *Decoder) setUndef(ptr reflect.Value, canonical bool) {
	if d.PerlCompat && canonical {
		ptr.Set(reflect.ValueOf(perlCanonicalUndef))
	} else if d.PerlCompat {
		ptr.Set(reflect.ValueOf(&PerlUndef{}))
	} else {
		switch ptr.Kind() {
		case reflect.Ptr, reflect.Map, reflect.Slice:
			ptr.Set(reflect.Zero(ptr.Type()))
		}
	}
}

func setInt(ptr reflect.Value, i int) {
	switch ptr.Kind() {
	case reflect.Int, reflect.Int8, reflect.Int16, reflect.Int32, reflect.Int64:
		ptr.SetInt(int64(i))

	case reflect.Uint, reflect.Uint8, reflect.Uint16, reflect.Uint32, reflect.Uint64:
		ptr.SetUint(uint64(i))

	default:
		panic(&reflect.ValueError{Method: "sereal.setInt", Kind: ptr.Kind()})
	}
}

var (
	perlVStringType    = reflect.TypeOf(PerlVString{})
	perlVStringPtrType = reflect.TypeOf(&PerlVString{})
)

// setVString stores a decoded v-string into a PerlVString, *PerlVString,
// compatible interface or string (its spelling) target
func setVString(ptr reflect.Value, v *PerlVString) error {
	switch {
	case ptr.Type() == perlVStringType:
		ptr.Set(reflect.ValueOf(*v))
	case perlVStringPtrType.AssignableTo(ptr.Type()):
		ptr.Set(reflect.ValueOf(v))
	case ptr.Kind() == reflect.String:
		ptr.SetString(v.Spelling)
	default:
		return &reflect.ValueError{Method: "sereal.setVString", Kind: ptr.Kind()}
	}
	return nil
}

func setBinary(ptr reflect.Value, val []byte) {
	switch ptr.Kind() {
	case reflect.Slice:
		if ptr.Type().Elem().Kind() == reflect.Uint8 && ptr.IsNil() {
			slice := make([]byte, len(val))
			ptr.Set(reflect.ValueOf(slice))
		}

		reflect.Copy(ptr, reflect.ValueOf(val))

	case reflect.Array:
		reflect.Copy(ptr.Slice(0, ptr.Len()), reflect.ValueOf(val))

	case reflect.String:
		ptr.SetString(string(val))

	default:
		panic(&reflect.ValueError{Method: "sereal.setBinary", Kind: ptr.Kind()})
	}
}

func varintdecode(by []byte) (n int, sz int, err error) {
	s := uint(0) // shift count
	for i, b := range by {
		if i == 9 && b > 1 {
			// the tenth byte may only hold bit 63: anything else overflows
			return 0, i + 1, ErrCorrupt{errBadVarint}
		}

		n |= int(b&0x7f) << s
		s += 7

		if (b & 0x80) == 0 {
			return n, i + 1, nil
		}

		if s > 63 {
			// too many continuation bits
			return 0, i + 1, ErrCorrupt{errBadVarint}
		}
	}

	// byte without continuation bit
	return 0, len(by), ErrCorrupt{errBadVarint}
}

func findUnmarshaler(ptr reflect.Value) (encoding.BinaryUnmarshaler, bool) {
	if ptr.Kind() == reflect.Ptr && ptr.IsNil() {
		p := reflect.New(ptr.Type().Elem())
		ptr.Set(p)
	}

	if obj, ok := ptr.Interface().(encoding.BinaryUnmarshaler); ok {
		return obj, true
	}

	pptr := ptr.Addr()

	if obj, ok := pptr.Interface().(encoding.BinaryUnmarshaler); ok {
		return obj, true
	}

	return nil, false
}

// RegisterName registers the named class with an instance of 'value'.  When the
// decoder finds a FREEZE tag with the given class, the binary data will be
// passed to value's UnmarshalBinary method.
func (d *Decoder) RegisterName(name string, value interface{}) {
	if d.umcache == nil {
		d.umcache = make(map[string]reflect.Type)
	}

	rv := reflect.ValueOf(value)
	if _, ok := value.(encoding.BinaryUnmarshaler); ok {
		d.umcache[name] = rv.Type()
		return
	}

	prv := rv.Addr()
	if _, ok := prv.Interface().(encoding.BinaryUnmarshaler); ok {
		d.umcache[name] = prv.Type()
		return
	}

	panic(fmt.Sprintf("unable to register type %s: not encoding.BinaryUnmarshaler", rv.Type()))
}

func (d *Decoder) getUnmarshalerType(name string) (reflect.Type, bool) {
	if d.umcache == nil {
		return nil, false
	}

	val, ok := d.umcache[name]
	return val, ok
}

func instantiateZero(typ reflect.Type) reflect.Value {
	if typ.Kind() == reflect.Ptr {
		return reflect.New(typ.Elem())
	}

	v := reflect.New(typ)
	return v.Addr()
}

// DecompressDocument changes the compression type of a Sereal document without performing a full re-serialization
//
// One use case is to use this before decoding, to avoid the implicit allocation.
// Bodies that decompress to more than DefaultMaxUncompressedSize bytes are
// rejected with ErrMaxUncompressedSize.
func DecompressDocument(dst, b []byte) (r []byte, err error) {
	defer func() {
		if r := recover(); r != nil {
			err = recoverError(r)
		}
	}()

	header, err := checkHeader(b)
	if err != nil {
		return nil, err
	}

	// decompressing would invalidate the checksum, and re-signing needs a key
	if header.hasChecksum {
		return nil, ErrChecksummedDocument
	}

	decomp, err := documentDecompressor(header.version, header.doctype, false)
	if err != nil {
		return nil, err
	}

	bodyStart := headerSize + header.suffixSize

	if bodyStart > len(b) || bodyStart < 0 {
		return nil, ErrCorrupt{errBadOffset}
	}

	if decomp != nil {
		var decompressInto []byte
		if dst != nil && len(dst) >= len(b) {
			decompressInto = dst[bodyStart:]
		} else {
			decompressInto = nil
		}

		decompBody, err := decomp.decompress(decompressInto, b[bodyStart:], DefaultMaxUncompressedSize)
		if err != nil {
			return nil, err
		}

		if len(dst) > 0 && hasSameBuffer(decompBody, dst) {
			copy(dst[0:bodyStart], b[0:bodyStart])
			dst = dst[0 : bodyStart+len(decompBody)]
		} else {
			dst = make([]byte, 0, bodyStart+len(decompBody))
			dst = append(dst, b[0:bodyStart]...)
			dst = append(dst, decompBody...)
		}

		// set type to 0 (not compressed)
		dst[4] &= 0x0f
	} else {
		dst = append(dst[:0], b...)
	}

	return dst, nil
}

// hasSameBuffer returns true if the two slices share the same array (slices with capacity 0 share nothing)
func hasSameBuffer(a, b []byte) bool {
	aCap, bCap := cap(a), cap(b)
	if aCap == 0 || bCap == 0 {
		return false
	}
	aExt, bExt := a[:aCap], b[:bCap]

	return &aExt[aCap-1] == &bExt[bCap-1]
}
