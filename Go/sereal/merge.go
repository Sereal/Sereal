package sereal

import (
	"encoding/binary"
	"errors"
	"fmt"
	"math"
	"sort"
)

type topLevelElementType int

// Top-level data structures for merged documents
const (
	TopLevelArray topLevelElementType = iota
	TopLevelArrayRef
	// TopLevelHash
	// TopLevelHashRef
)

const hashKeysValuesFlag = uint32(1 << 31)

// Merger merges multiple sereal documents without reconstructing them
type Merger struct {
	buf        []byte
	strTable   map[string]int
	objTable   map[string]int
	version    int
	length     int
	lenOffset  int
	bodyOffset int // 1-based

	// public arguments

	// TopLevelElement allows a user to choose what container will be used
	// at top level. Available options: array, arrayref, hash, hashref
	TopLevelElement topLevelElementType

	// optionally compress the main payload of the document using SnappyCompressor or ZlibCompressor
	// CompressionThreshold specifies threshold in bytes above which compression is attempted: 1024 bytes by default
	Compression          compressor
	CompressionThreshold int

	// If enabled, merger will deduplicate all strings it meets.
	// Otherwise, only hash key and class names will be deduplicated
	DedupeStrings bool

	// If enabled, KeepFlat keeps flat structture of final document.
	// Specifically, consider two arrays [A,B,C] and [D,E,F]:
	// - when KeepFlat == false, the result of merging is [[A,B,C],[D,E,F]]
	// - when KeepFlat == true, the result is [A,B,C,D,E,F]
	//   This mode is relevant only to top level elements; a document whose
	//   top level is not an array is appended as a single element
	KeepFlat bool

	// give a hint to encoder about expected size of encoded data
	ExpectedSize uint

	// MaxRecursionDepth is the deepest nesting of arrays, hashes and
	// objects accepted in an input document; 0 means
	// DefaultMaxRecursionDepth and a negative value disables the limit
	MaxRecursionDepth int

	// MaxUncompressedSize is the largest decompressed input body accepted,
	// in bytes; 0 means DefaultMaxUncompressedSize and a negative value
	// disables the limit
	MaxUncompressedSize int

	// moved bool fields here to make struct smaller
	inited   bool
	finished bool
}

type mergerDoc struct {
	buf        []byte
	trackIdxs  []int
	trackTable map[int]int
	version    int
	startIdx   int // 0-based
	bodyOffset int // 1-based
}

// NewMerger returns a merger that writes the default protocol version.
func NewMerger() *Merger {
	return &Merger{
		TopLevelElement:      TopLevelArrayRef,
		CompressionThreshold: 1024,
	}
}

// NewMergerV2 returns a merger for processing sereal v2 documents
func NewMergerV2() *Merger {
	return &Merger{
		version:              2,
		TopLevelElement:      TopLevelArrayRef,
		CompressionThreshold: 1024,
	}
}

// NewMergerV3 returns a merger for processing sereal v3 documents
func NewMergerV3() *Merger {
	return &Merger{
		version:              3,
		TopLevelElement:      TopLevelArrayRef,
		CompressionThreshold: 1024,
	}
}

// NewMergerV7 returns a merger that writes protocol version 7.
func NewMergerV7() *Merger {
	return &Merger{
		version:              7,
		TopLevelElement:      TopLevelArrayRef,
		CompressionThreshold: 1024,
	}
}

func (m *Merger) initMerger() error {
	if m.inited {
		return nil
	}

	// initialize internal fields
	m.strTable = make(map[string]int)
	m.objTable = make(map[string]int)

	if m.ExpectedSize > 0 {
		m.buf = make([]byte, headerSize, m.ExpectedSize)
	} else {
		m.buf = make([]byte, headerSize)
	}

	if m.version == 0 {
		m.version = ProtocolVersion
	}

	switch {
	case m.version > MaxProtocolVersion:
		return fmt.Errorf("protocol version '%v' not yet supported", m.version)
	case m.version < 3:
		binary.LittleEndian.PutUint32(m.buf[:4], magicHeaderBytes)
	default:
		binary.LittleEndian.PutUint32(m.buf[:4], magicHeaderBytesHighBit)
	}

	m.buf[4] = byte(m.version)    // fill version
	m.buf = append(m.buf, 0)      // no header
	m.bodyOffset = len(m.buf) - 1 // remember body offset

	// append top level tags
	switch m.TopLevelElement {
	case TopLevelArray:
		if m.version >= 7 {
			m.buf = append(m.buf, typeREFN)
		}
	case TopLevelArrayRef:
		m.buf = append(m.buf, typeREFN)
	default:
		return errors.New("invalid TopLevelElement")
	}
	m.buf = append(m.buf, typeARRAY)

	// remember len offset + pad bytes for length
	m.lenOffset = len(m.buf)
	for i := 0; i < binary.MaxVarintLen32; i++ {
		m.buf = append(m.buf, typePAD)
	}

	m.inited = true
	return nil
}

// Append adds the sereal document b and returns the number of elements added to the top-level structure
func (m *Merger) Append(b []byte) (n int, err error) {
	if err := m.initMerger(); err != nil {
		return 0, err
	}

	if m.finished {
		return 0, errors.New("finished document")
	}

	start := len(m.buf)
	defer func() {
		if r := recover(); r != nil {
			m.buf = m.buf[:start]
			m.forgetFrom(start - m.bodyOffset)
			n, err = 0, recoverError(r)
		}
	}()

	// never read past len(b), even where the capacity allows it
	b = b[:len(b):len(b)]

	docHeader, err := checkHeader(b)
	if err != nil {
		return 0, err
	}

	// the merged document cannot carry the checksums of its inputs
	if docHeader.hasChecksum {
		return 0, ErrChecksummedDocument
	}
	if docHeader.version >= 7 && m.version < 7 {
		return 0, errors.New("sereal: merging protocol version 7 input requires NewMergerV7")
	}

	bodyStart := headerSize + docHeader.suffixSize
	doc := mergerDoc{
		buf:        b[bodyStart:],
		version:    int(docHeader.version),
		startIdx:   0,
		bodyOffset: -1, // 1-based offsets
	}

	if doc.version == 1 {
		// offsets are relative to the start of the document
		doc.bodyOffset = -bodyStart
	}

	decomp, err := documentDecompressor(docHeader.version, docHeader.doctype, false)
	if err != nil {
		return 0, err
	}

	if decomp != nil {
		if doc.buf, err = decomp.decompress(nil, doc.buf, uncompressedLimit(m.MaxUncompressedSize)); err != nil {
			return 0, err
		}
	}
	if doc.version >= 7 {
		doc.startIdx, err = declarationPrefixSize(doc.buf)
		if err != nil {
			return 0, err
		}
	}

	oldLength := m.length
	lastElementOffset := len(m.buf)

	// first pass: build table of tracked tags
	if err := m.buildTrackTable(&doc); err != nil {
		return 0, err
	}

	// preallocate memory
	// copying data from doc.buf might seem to be unefficient,
	// but profiling/benchmarking shows that there is no
	// difference between growing slice by append() or via new() + copy()
	m.buf = append(m.buf, doc.buf...)
	m.buf = m.buf[:lastElementOffset]

	// second pass: do the work
	if err := m.mergeItems(&doc); err != nil {
		m.buf = m.buf[0:lastElementOffset] // remove appended stuff
		m.forgetFrom(lastElementOffset - m.bodyOffset)
		return 0, err
	}

	return m.length - oldLength, nil
}

// forgetFrom drops the deduplication entries at merged offsets from offs on
func (m *Merger) forgetFrom(offs int) {
	for s, o := range m.strTable {
		if o >= offs {
			delete(m.strTable, s)
		}
	}
	for s, o := range m.objTable {
		if o >= offs {
			delete(m.objTable, s)
		}
	}
}

// Finish is called to terminate the merging process
func (m *Merger) Finish() (b []byte, err error) {
	defer func() {
		if r := recover(); r != nil {
			b, err = nil, recoverError(r)
		}
	}()

	if err := m.initMerger(); err != nil {
		return m.buf, err
	}

	if !m.finished {
		m.finished = true
		binary.PutUvarint(m.buf[m.lenOffset:], uint64(m.length))

		if m.Compression != nil && (m.CompressionThreshold == 0 || len(m.buf) >= m.CompressionThreshold) {
			compressed, err := m.Compression.compress(m.buf[m.bodyOffset+1:])
			if err != nil {
				return m.buf, err
			}

			// TODO think about some optimizations here
			copy(m.buf[m.bodyOffset+1:], compressed)
			m.buf = m.buf[:len(compressed)+m.bodyOffset+1]

			// verify compressor, there was little point in veryfing compressor in initMerger()
			// because use can change it meanwhile
			switch comp := m.Compression.(type) {
			case SnappyCompressor:
				if !comp.Incremental {
					return nil, errors.New("non-incremental snappy compression is not supported")
				}

				m.buf[4] |= byte(serealSnappyIncremental) << 4

			case ZlibCompressor:
				if m.version < 3 {
					return nil, errors.New("zlib compression only valid for v3 documents and up")
				}

				m.buf[4] |= byte(serealZlib) << 4

			case ZstdCompressor:
				if m.version < 4 {
					return nil, errors.New("zstd compression only valid for v4 documents and up")
				}
				m.buf[4] |= byte(serealZstd) << 4

			default:
				return nil, errors.New("unknown compressor")
			}
		}
	}

	return m.buf, nil
}

func (m *Merger) buildTrackTable(doc *mergerDoc) error {
	buf := doc.buf
	idx := doc.startIdx
	if idx < 0 || idx > len(buf) {
		return errors.New("invalid index")
	}

	doc.trackTable = make(map[int]int)
	doc.trackIdxs = make([]int, 0)

	for idx < len(buf) {
		tag := buf[idx]

		if (tag & trackFlag) == trackFlag {
			doc.trackTable[idx-doc.bodyOffset] = -1
			tag &^= trackFlag
		}

		//fmt.Printf("%x (%x) at %d (%d)\n", tag, buf[idx], idx, idx - doc.bodyOffset)

		switch {
		case tag < typeVARINT,
			tag == typePAD, tag == typeREFN, tag == typeWEAKEN,
			tag == typeUNDEF, tag == typeCANONICAL_UNDEF && doc.version >= 3,
			tag == typeTRUE, tag == typeFALSE,
			tag == typeREGEXP, tag == typeOBJECT, tag == typeOBJECT_FREEZE:
			idx++

		case (tag == typeNO || tag == typeYES) && doc.version >= 5:
			idx++

		case tag == typeEXTEND:
			if doc.version < 6 {
				return ErrCorrupt{errExtendVersion}
			}
			ln, err := extendSize(buf[idx:])
			if err != nil {
				return err
			}
			if m.version < 6 {
				return ErrVStringVersion
			}
			idx += ln

		case tag == typeVARINT, tag == typeZIGZAG, tag == typeNEG_VARINT:
			if tag == typeNEG_VARINT && doc.version < 6 {
				return ErrCorrupt{errNegVarintVersion}
			}
			_, sz, err := varintdecode(buf[idx+1:])
			if err != nil {
				return err
			}
			idx += sz + 1

		case tag == typeFLOAT:
			idx += 5 // 4 bytes + tag

		case tag == typeDOUBLE:
			idx += 9 // 8 bytes + tag

		case tag == typeFLOAT128 && doc.version >= 5:
			if m.version < 5 {
				return ErrFloat128Version
			}
			idx += 17

		case tag == typeLONG_DOUBLE:
			if m.version >= 7 {
				return ErrUnsupportedLongDouble
			}
			idx += 17 // 16 bytes + tag

		case tag == typeBINARY, tag == typeSTR_UTF8:
			ln, sz, err := varintdecode(buf[idx+1:])
			if err != nil {
				return err
			}
			idx += sz + ln + 1

			if ln < 0 || ln > math.MaxUint32 {
				return fmt.Errorf("bad size for string: %d", ln)
			} else if idx > len(buf) {
				return fmt.Errorf("truncated document, expect %d bytes", len(buf)-idx)
			}

		case tag == typeARRAY, tag == typeHASH:
			_, sz, err := varintdecode(buf[idx+1:])
			if err != nil {
				return err
			}
			idx += sz + 1

		case tag == typeCOPY, tag == typeALIAS, tag == typeREFP,
			tag == typeOBJECTV, tag == typeOBJECTV_FREEZE:

			offset, sz, err := varintdecode(buf[idx+1:])
			if err != nil {
				return err
			}
			// the target must lie in the body, before this tag
			if offset < doc.startIdx-doc.bodyOffset || offset >= idx-doc.bodyOffset {
				return fmt.Errorf("tag %d refers to invalid offset: %d", tag, offset)
			}

			if tag == typeCOPY && !isShallowStringish(buf[offset+doc.bodyOffset]&^trackFlag) {
				return ErrCorrupt{errCopyTarget}
			}

			doc.trackTable[offset] = -1
			idx += sz + 1

		case tag >= typeARRAYREF_0 && tag < typeARRAYREF_0+16:
			idx++

		case tag >= typeHASHREF_0 && tag < typeHASHREF_0+16:
			idx++

		case tag >= typeSHORT_BINARY_0 && tag < typeSHORT_BINARY_0+32:
			idx += 1 + int(tag&0x1F)

		case tag == typePACKET_START:
			return errors.New("unexpected start of new document")

		default:
			return fmt.Errorf("unknown tag: %d (0x%x) at offset %d", tag, tag, idx)
		}
	}

	for idx := range doc.trackTable {
		doc.trackIdxs = append(doc.trackIdxs, idx)
	}

	sort.Ints(doc.trackIdxs)
	return nil
}

func (m *Merger) mergeItems(doc *mergerDoc) error {
	mbuf := m.buf
	dbuf := doc.buf
	didx := doc.startIdx

	expElements, offset, err := m.expectedElements(dbuf[didx:])
	if err != nil {
		return err
	}
	if expElements < 0 || expElements > len(dbuf)-didx {
		return fmt.Errorf("bad amount of expected elements: %d", expElements)
	}

	didx += offset

	// stack is needed for three things:
	// - keep track of expected things
	// - verify document consistency
	// if a value put on stack has the highest significant bit on,
	// it means that hash keys/values are processed
	stack := make([]uint32, 0, 16) // preallocate 16 nested levels
	stack = append(stack, uint32(expElements))

	maxDepth := m.MaxRecursionDepth
	if maxDepth == 0 {
		maxDepth = DefaultMaxRecursionDepth
	}
	refNext := false

LOOP:
	for didx < len(dbuf) {
		tag := dbuf[didx]
		tag &^= trackFlag

		docRelativeIdx := didx - doc.bodyOffset
		mrgRelativeIdx := len(mbuf) - m.bodyOffset
		trackme := len(doc.trackIdxs) > 0 && doc.trackIdxs[0] == docRelativeIdx

		level := len(stack) - 1
		for stack[level]&^hashKeysValuesFlag == 0 {
			stack = stack[:level]
			level--

			if level < 0 {
				break LOOP
			}
		}

		// If m.DedupeStrings is true - dedup all strings, otherwise dedup only hash keys and class names.
		// The trick with stack[level] % 2 == 0 works because stack[level] for hashes is always even at
		// the beggining (for each item in hash we expect key and value). In practise it means,
		// that if stack[level] is even - a key is being processed, if stack[level] is odd - value is being processed
		dedupString := m.DedupeStrings || ((stack[level]&hashKeysValuesFlag) == hashKeysValuesFlag && stack[level]%2 == 0)

		//fmt.Printf("0x%x (0x%x) at didx: %d (rlt: %d) len(dbuf): %d\n", tag, dbuf[didx], didx, didx-doc.bodyOffset, len(dbuf))
		//fmt.Printf("level: %d, value: %d len: %d\n", level, stack[level], len(stack))
		//fmt.Println("------")

		switch {
		case tag < typeVARINT, tag == typeUNDEF, tag == typeTRUE, tag == typeFALSE, tag == typeSHORT_BINARY_0:
			mbuf = append(mbuf, dbuf[didx])
			didx++

		case tag == typeNO, tag == typeYES, tag == typeCANONICAL_UNDEF:
			mbuf = append(mbuf, tagForVersion(tag, m.version)|(dbuf[didx]&trackFlag))
			didx++

		case tag == typePAD, tag == typeREFN, tag == typeWEAKEN:
			// this elemets are fake ones, so stack counter should not be decreased
			// but, I don't want to create another if-branch, so fake it
			stack[level]++
			mbuf = append(mbuf, dbuf[didx])
			didx++

		case tag == typeNEG_VARINT:
			magnitude, sz := binary.Uvarint(dbuf[didx+1:])
			if sz <= 0 {
				return ErrCorrupt{errBadVarint}
			}
			if magnitude == 0 || magnitude > 1<<63 {
				return ErrCorrupt{errBadNegVarint}
			}
			if m.version < 6 {
				mbuf = append(mbuf, typeZIGZAG|(dbuf[didx]&trackFlag))
				mbuf = binary.AppendUvarint(mbuf, 2*magnitude-1)
			} else {
				mbuf = append(mbuf, dbuf[didx:didx+sz+1]...)
			}
			didx += sz + 1

		case tag == typeVARINT, tag == typeZIGZAG:
			_, sz, err := varintdecode(dbuf[didx+1:])
			if err != nil {
				return err
			}
			mbuf = append(mbuf, dbuf[didx:didx+sz+1]...)
			didx += sz + 1

		case tag == typeEXTEND:
			ln, err := extendSize(dbuf[didx:])
			if err != nil {
				return err
			}
			mbuf = append(mbuf, dbuf[didx:didx+ln]...)
			didx += ln

		case tag == typeFLOAT, tag == typeDOUBLE, tag == typeLONG_DOUBLE, tag == typeFLOAT128, tag == typeSHORT_BINARY_0+1:
			var length int
			switch tag {
			case typeFLOAT:
				length = 5 // 4 bytes + tag
			case typeDOUBLE:
				length = 9 // 8 bytes + tag
			case typeLONG_DOUBLE, typeFLOAT128:
				length = 17 // 16 bytes + tag
			default:
				length = 2
			}
			if length > len(dbuf)-didx {
				return ErrTruncated
			}
			mbuf = append(mbuf, dbuf[didx:didx+length]...)
			didx += length

		case tag == typeBINARY, tag == typeSTR_UTF8, tag > typeSHORT_BINARY_0+1 && tag < typeSHORT_BINARY_0+32:
			// I don't want to call readString here because of performance reasons:
			// this path is the hot spot, so keep it overhead-free as much as possible

			var ln, sz int
			if tag > typeSHORT_BINARY_0 {
				ln = int(tag & 0x1F) // get length from tag
			} else {
				var err error
				ln, sz, err = varintdecode(dbuf[didx+1:])
				if err != nil {
					return err
				}
			}

			length := sz + ln + 1
			if ln < 0 || ln > math.MaxUint32 {
				return fmt.Errorf("bad size for string: %d", ln)
			} else if didx+length > len(dbuf) {
				return fmt.Errorf("truncated document, expect %d bytes", len(dbuf)-didx-length)
			}

			if dedupString {
				val := dbuf[didx+sz+1 : didx+length]
				if savedOffset, ok := m.strTable[string(val)]; ok {
					mbuf = appendTagVarint(mbuf, typeCOPY, uint(savedOffset))
					mrgRelativeIdx = savedOffset
				} else {
					m.strTable[string(val)] = mrgRelativeIdx
					mbuf = append(mbuf, dbuf[didx:didx+length]...)
				}
			} else {
				mbuf = append(mbuf, dbuf[didx:didx+length]...)
			}

			didx += length

		case tag == typeCOPY, tag == typeREFP, tag == typeALIAS,
			tag == typeOBJECTV, tag == typeOBJECTV_FREEZE:

			offset, sz, err := varintdecode(dbuf[didx+1:])
			if err != nil {
				return err
			}
			targetOffset, ok := doc.trackTable[offset]

			if !ok || targetOffset < 0 {
				return errors.New("bad target offset at COPY, ALIAS or REFP tag")
			}

			mbuf = appendTagVarint(mbuf, dbuf[didx], uint(targetOffset))
			didx += sz + 1

			if tag == typeALIAS || tag == typeREFP {
				mbuf[targetOffset+m.bodyOffset] |= trackFlag
			} else if tag == typeOBJECTV || tag == typeOBJECTV_FREEZE {
				stack = append(stack, 1)
			}

		case tag == typeARRAY, tag == typeHASH:
			if m.version >= 7 && !refNext {
				return ErrCorrupt{errBareAggregate}
			}
			ln, sz, err := varintdecode(dbuf[didx+1:])
			if err != nil {
				return err

			}
			// every element takes at least one byte
			if ln < 0 || ln > len(dbuf)-didx || (tag == typeHASH && ln > (len(dbuf)-didx)/2) {
				return errors.New("bad array or hash length")
			}

			mbuf = append(mbuf, dbuf[didx:didx+sz+1]...)
			didx += sz + 1

			if tag == typeHASH {
				stack = append(stack, uint32(ln*2)|hashKeysValuesFlag)
			} else {
				stack = append(stack, uint32(ln))
			}

		case (tag >= typeARRAYREF_0 && tag < typeARRAYREF_0+16) || (tag >= typeHASHREF_0 && tag < typeHASHREF_0+16):
			mbuf = append(mbuf, dbuf[didx])
			didx++

			// for hash read 2*ln items
			if tag >= typeHASHREF_0 {
				stack = append(stack, uint32(tag&0xF*2)|hashKeysValuesFlag)
			} else {
				stack = append(stack, uint32(tag&0xF))
			}

		case tag == typeREGEXP:
			offset, str, err := readString(dbuf[didx+1:])
			if err != nil {
				return err
			}

			sizeToCopy := offset + len(str) + 1
			offset, str, err = readString(dbuf[didx+sizeToCopy:])
			if err != nil {
				return err
			}

			sizeToCopy += offset + len(str)
			mbuf = append(mbuf, dbuf[didx:didx+sizeToCopy]...)
			didx += sizeToCopy

		case tag == typeOBJECT, tag == typeOBJECT_FREEZE:
			// skip main tag for a second, and parse <STR-TAG>
			offset, str, err := readString(dbuf[didx+1:])
			if err != nil {
				return err
			}

			length := offset + len(str) + 1 // respect typeOBJECT tag
			if savedOffset, ok := m.objTable[string(str)]; ok {
				if tag == typeOBJECT {
					mbuf = appendTagVarint(mbuf, typeOBJECTV, uint(savedOffset))
				} else {
					mbuf = appendTagVarint(mbuf, typeOBJECTV_FREEZE, uint(savedOffset))
				}

				mrgRelativeIdx = savedOffset
			} else {
				// +1 because we should refer to string tag, not object tag
				mrgRelativeIdx++
				m.objTable[string(str)] = mrgRelativeIdx
				mbuf = append(mbuf, dbuf[didx:didx+length]...)
			}

			// parse <ITEM-TAG>
			stack = append(stack, 1)
			didx += length

		case tag == typePACKET_START:
			return errors.New("unexpected start of new document")

		default:
			return fmt.Errorf("unknown tag: %d (0x%x) at offset %d", tag, tag, didx)
		}
		if tag != typePAD {
			refNext = tag == typeREFN
		}

		if maxDepth > 0 && len(stack) > maxDepth {
			return ErrMaxRecursionLimit
		}

		stack[level]--

		if trackme {
			// if tag is tracked, remember its offset
			doc.trackTable[docRelativeIdx] = mrgRelativeIdx
			doc.trackIdxs = doc.trackIdxs[1:]
		}
	}

	// the document must hold every element its arrays and hashes declare
	for _, n := range stack {
		if n&^hashKeysValuesFlag != 0 {
			return ErrTruncated
		}
	}

	m.length += expElements
	m.buf = mbuf
	return nil
}

func (m *Merger) expectedElements(b []byte) (int, int, error) {
	// a top level that is not an array is merged as a single element
	if m.KeepFlat && len(b) > 0 {
		tag0 := b[0] &^ trackFlag
		var tag1 byte
		if len(b) > 1 {
			tag1 = b[1] &^ trackFlag
		}

		switch m.TopLevelElement {
		case TopLevelArray:
			if tag0 == typeARRAY {
				ln, sz, err := varintdecode(b[1:])
				return ln, sz + 1, err
			}

		case TopLevelArrayRef:
			if tag0 == typeREFN && tag1 == typeARRAY {
				ln, sz, err := varintdecode(b[2:])
				return ln, sz + 2, err
			} else if tag0 >= typeARRAYREF_0 && tag0 < typeARRAYREF_0+16 {
				return int(tag0 & 0xF), 1, nil
			}
		}
	}

	return 1, 0, nil // by default expect only one element
}

// extendSize returns the size of the EXTEND element at the start of b: the
// tag, the id and, for v-strings, the length varint and spelling
func extendSize(b []byte) (int, error) {
	if len(b) < 2 {
		return 0, errors.New("truncated EXTEND tag")
	}

	switch b[1] {
	case extDECLARE:
		return 0, ErrCorrupt{errMisplacedDeclaration}
	case extUNDEF_DEADLY:
		// A merger must not copy this diagnostic tag into encoded output.
		return 0, ErrUndefDeadlyTag
	case extVSTRING_BINARY, extVSTRING_UTF8:
		ln, sz, err := varintdecode(b[2:])
		if err != nil {
			return 0, err
		}
		if ln < 0 || ln > len(b)-2-sz {
			return 0, fmt.Errorf("truncated document, expect %d bytes", ln)
		}
		return 2 + sz + ln, nil
	}

	return 0, fmt.Errorf("unknown extended tag id: %d (0x%x)", b[1], b[1])
}

func isShallowStringish(tag byte) bool {
	return tag == typeBINARY || tag == typeSTR_UTF8 || (tag >= typeSHORT_BINARY_0 && tag < typeSHORT_BINARY_0+32)
}

func readString(buf []byte) (int, []byte, error) {
	if len(buf) == 0 {
		return 0, nil, ErrTruncated
	}

	tag := buf[0]
	tag &^= trackFlag

	if !isShallowStringish(tag) {
		return 0, nil, fmt.Errorf("expected stringish but found %d (0x%x)", int(tag), int(tag))
	}

	var ln, offset int
	if tag > typeSHORT_BINARY_0 {
		ln = int(tag & 0x1F) // get length from tag
	} else {
		var err error
		ln, offset, err = varintdecode(buf[1:])
		if err != nil {
			return 0, nil, err
		}
	}

	offset++ // respect tag itself
	if ln < 0 || ln > math.MaxUint32 {
		return 0, nil, fmt.Errorf("bad size for string: %d", ln)
	} else if offset+ln > len(buf) {
		return 0, nil, fmt.Errorf("truncated document, expect %d bytes", len(buf)-ln-offset)
	}

	return offset, buf[offset : offset+ln], nil
}

func appendTagVarint(by []byte, tag byte, n uint) []uint8 {
	// the slice should be allocated on stack due to escape analysis
	varintBuf := make([]byte, binary.MaxVarintLen64)
	varintBuf[0] = tag

	idx := 1
	for n >= 0x80 {
		varintBuf[idx] = byte(n) | 0x80
		n >>= 7
		idx++
	}

	varintBuf[idx] = byte(n)
	return append(by, varintBuf[:idx+1]...)
}
