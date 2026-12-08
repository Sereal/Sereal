package com.booking.sereal;

import com.booking.sereal.impl.RefpMap;
import com.github.luben.zstd.Zstd;
import com.github.luben.zstd.ZstdException;

import java.io.ByteArrayOutputStream;
import java.math.BigInteger;
import org.xerial.snappy.Snappy;

import java.io.IOException;
import java.lang.ref.WeakReference;
import java.nio.charset.Charset;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.function.Consumer;
import java.util.regex.Pattern;
import java.util.regex.PatternSyntaxException;
import java.util.zip.DataFormatException;
import java.util.zip.Inflater;

/**
 * Sereal decoder with Perl-like interface.
 * <p>
 * This class can be used to decoder Perl-like data-structures: (boxed) primitive types, strings, arrays
 * and maps.
 */
public class Decoder implements SerealHeader {

  private static final DecoderOptions DEFAULT_OPTIONS = new DecoderOptions();
  private static final Charset charset_utf8 = Charset.forName("UTF-8");
  private static final Charset charset_latin1 = Charset.forName("ISO-8859-1");
  private final boolean perlRefs;
  private final boolean perlAlias;
  private final boolean preserveUndef;
  private final boolean refuseSnappy;
  private final boolean refuseZlib;
  private final boolean refuseZstd;
  private final boolean preferLatin1;
  private final boolean forceJavaStringForByteArrayValues;
  private final boolean refuseObjects;
  private final boolean stripObjects;
  private final TypeMapper typeMapper;
  private final boolean useObjectArray;
  private final int decodeBufferSize;
  private final int maxSize;

  private final int maxRecursionDepth;
  private final int maxNumMapEntries;
  private final int maxNumArrayEntries;
  private final int maxStringLength;

  private final byte[][] checksumKeys;
  private final SerealChecksum.Policy checksumPolicy;
  private final Consumer<String> checksumWarningHandler;
  private final String undefDeadlyPolicy;
  private final Consumer<String> undefDeadlyWarningHandler;

  private byte[] data;
  private int position, end;
  private ByteArray originalData;
  // where we track items for REFP purposes
  private RefpMap tracked = new RefpMap();
  private int protocolVersion = -1;
  private int encoding = -1;
  private int baseOffset = Integer.MAX_VALUE;
  private int firstValuePosition;
  private long userHeaderPosition = -1;
  private long userHeaderSize = -1;
  // checksum envelope (protocol version 6): the body lives in [payloadStart, payloadEnd)
  private boolean hasChecksum;
  private int payloadStart = -1;
  private int payloadEnd = -1;
  private Inflater inflater;

  private int recursionDepth = 0;
  // set while decoding the target of a COPY tag, which may not contain another COPY
  private boolean inCopy;

  /** Create a new Decoder with default options. */
  public Decoder() {
    this(DEFAULT_OPTIONS);
  }

  /**
   * Create a new Decoder with the specified options.
   *
   * @param options {@link DecoderOptions} to apply.
   */
  public Decoder(DecoderOptions options) {
    perlRefs = options.perlReferences();
    perlAlias = options.perlAliases();
    preserveUndef = options.preserveUndef();
    refuseSnappy = options.refuseSnappy();
    refuseZlib = options.refuseZlib();
    refuseZstd = options.refuseZstd();
    preferLatin1 = options.preferLatin1();
    forceJavaStringForByteArrayValues = options.forceJavaStringForByteArrayValues();
    refuseObjects = options.refuseObjects();
    stripObjects = options.stripObjects();
    typeMapper = options.typeMapper();
    useObjectArray = typeMapper.useObjectArray();
    decodeBufferSize = options.bufferSize();
    maxSize = options.maxBufferSize();

    maxRecursionDepth = options.maxRecursionDepth();
    maxNumMapEntries = options.maxNumMapEntries();
    maxNumArrayEntries = options.maxNumArrayEntries();
    maxStringLength = options.maxStringLength();

    checksumKeys = options.checksumKeys();
    checksumPolicy = options.checksumPolicy();
    checksumWarningHandler = options.checksumWarningHandler();
    undefDeadlyPolicy = options.undefDeadlyPolicy();
    undefDeadlyWarningHandler = options.undefDeadlyWarningHandler();
    checkChecksumOptions(checksumKeys, checksumPolicy);
  }

  static void checkChecksumOptions(byte[][] keys, SerealChecksum.Policy policy) {
    if (policy.minimumType >= 0
        && keys[0] == null && keys[1] == null && keys[2] == null) {
      throw new IllegalArgumentException("checksum policy " + policy + " requires at least one checksum key");
    }
  }

  private void checkHeader() throws SerealException {

    if ((end - position) < 4) {
      throw new SerealException("Invalid Sereal header: too few bytes");
    }

    int magic =
        ((int) (data[position] & 0xff) << 24)
            + ((int) (data[position + 1] & 0xff) << 16)
            + ((int) (data[position + 2] & 0xff) << 8)
            + ((int) (data[position + 3] & 0xff) << 0);
    position += 4;
    if (magic != MAGIC && magic != MAGIC_V3) {
      throw new SerealException(
          String.format("Invalid Sereal header (%08x): doesn't match magic", magic));
    }
  }

  private void checkHeaderSuffix() throws SerealException {
    long suffix_size = read_varint();
    long basePosition = position;
    if (suffix_size < 0 || suffix_size > end - position) {
      throw new SerealException("Sereal header suffix exceeds the available input");
    }

    userHeaderSize = 0;
    // protocol version 1 never looks inside the suffix
    if (protocolVersion >= 2 && suffix_size > 0) {
      byte bitfield = data[position++];

      if ((bitfield & 0x01) == 0x01) {
        userHeaderPosition = position;
        userHeaderSize = suffix_size - 1;
      }
    }

    // skip everything in the optional suffix part
    position = (int) (basePosition + suffix_size);
  }

  private void checkNoEOD() throws SerealException {

    if ((end - position) <= 0) {
      throw new SerealException("Unexpected end of data at byte " + position);
    }
  }

  private void checkProtoAndFlags() throws SerealException {

    if ((end - position) < 1) {
      throw new SerealException("Invalid Sereal header: no protocol/version byte");
    }

    int protoAndFlags = data[position++] & 0xff;
    protocolVersion = protoAndFlags & SRL_PROTOCOL_VERSION_MASK; // 4 bits for version
    hasChecksum = (protoAndFlags & SRL_ENCODING_CHECKSUM_FLAG & 0xff) != 0;

    if (protocolVersion < 1 || protocolVersion > MAX_PROTOCOL_VERSION) {
      throw new SerealException(
          String.format("Invalid Sereal header: unsupported protocol version %d", protocolVersion));
    }
    if (hasChecksum && protocolVersion < 6) {
      throw new SerealException("Checksummed Sereal documents require protocol version 6 or later");
    }
    checksumPolicy.checkPresence(hasChecksum);

    encoding = (protoAndFlags >> 4) & SRL_ENCODING_BASE_MASK;
    if (encoding == 1 && protocolVersion >= 2 && !hasChecksum) {
      // without an envelope, legacy Snappy data runs to the end of the input
      throw new SerealException("Non-incremental Snappy compression requires protocol version 1");
    } else if ((encoding == 1 || encoding == 2) && refuseSnappy) {
      throw new SerealException("Unsupported encoding: Snappy");
    } else if (encoding == 3 && refuseZlib) {
      throw new SerealException("Unsupported encoding: Zlib");
    } else if (encoding == 4 && refuseZstd) {
      throw new SerealException("Unsupported encoding: Zstd");
    } else if (encoding == 4 && protocolVersion < 4) {
      throw new SerealException(
          "Unsupported encoding zstd for protocol version " + protocolVersion);
    } else if (encoding < 0 || encoding > 4) {
      throw new SerealException("Unsupported encoding: unknown");
    }
  }

  /**
   * Indicates if the Sereal document has an header.
   *
   * @return {@code true} if the Sereal document has an header, {@code false} otherwise
   *
   * @throws SerealException if header cannot be parsed.
   */
  public boolean hasHeader() throws SerealException {
    parseHeader();

    return userHeaderSize > 0;
  }

  /**
   * Size of the Sereal header.
   *
   * @return Size of the Sereal header, 0 if there is no header.
   *
   * @throws SerealException if header cannot be parsed.
   */
  public long headerSize() throws SerealException {
    parseHeader();

    return userHeaderSize > 0 ? userHeaderSize : 0;
  }

  /**
   * Decode the Sereal document header and returns the decoded value.
   *
   * @return returns the header decoded value.
   *
   * @throws SerealException if header cannot be parsed.
   */
  public Object decodeHeader() throws SerealException {
    parseHeader();

    if (userHeaderSize <= 0) throw new SerealException("Sereal user header not present");
    byte[] originalData = data;
    int originalPosition = position, originalSize = end;
    int originalBaseOffset = baseOffset, originalFirstValuePosition = firstValuePosition;
    recursionDepth = 0;
    inCopy = false;
    try {
      data = originalData;
      end = (int) (userHeaderPosition + userHeaderSize);
      position = (int) userHeaderPosition;
      if (protocolVersion >= 7) {
        baseOffset = position - 1;
        firstValuePosition = position;
      }

      return readSingleValue();
    } catch (StackOverflowError error) {
      throw new SerealException("StackOverflowError: Reached recursion limit during deserialization");
    } finally {
      data = originalData;
      end = originalSize;
      position = originalPosition;
      baseOffset = originalBaseOffset;
      firstValuePosition = originalFirstValuePosition;
      resetTracked();
    }
  }

  private void parseHeader() throws SerealException {
    if (userHeaderSize >= 0) return;

    try {
      checkHeader();
      checkProtoAndFlags();
      checkHeaderSuffix();

      if (hasChecksum) {
        // verify before exposing header data or decompressing anything
        SerealChecksum.Envelope envelope = SerealChecksum.process(data, originalData.start, position, end,
            checksumKeys, checksumPolicy, checksumWarningHandler);
        payloadStart = envelope.payloadStart;
        payloadEnd = envelope.payloadEnd;
      } else {
        payloadStart = position;
        payloadEnd = end;
      }
    } catch (SerealException | RuntimeException e) {
      // leave the header unparsed, so that a later call cannot skip the checks
      userHeaderPosition = userHeaderSize = -1;
      position = originalData.start;
      end = originalData.start + originalData.length;
      throw e;
    }
  }

  /**
   * Decode the Sereal document body and returns the decoded value.
   *
   * @return the decoded value.
   *
   * @throws SerealException if data cannot be parsed.
   */
  public Object decode() throws SerealException {

    recursionDepth = 0;
    inCopy = false;

    if (data == null) {
      throw new SerealException("No data set");
    }

    parseHeader();

    position = payloadStart;
    end = payloadEnd;
    if (encoding != 0) {
      if (encoding == 1 || encoding == 2) uncompressSnappy();
      else if (encoding == 3) uncompressZlib();
      else if (encoding == 4) uncompressZstd();
      if (protocolVersion == 1) baseOffset = 0;
      else
        // because offsets start at 1
        baseOffset = -1;
    } else {
      if (protocolVersion == 1) baseOffset = 0;
      else
        // because offsets start at 1
        baseOffset = position - 1;
    }
    Object out;
    try {
      if (protocolVersion >= 7) {
        position = V7Declarations.rootPosition(data, position, end);
        firstValuePosition = position;
      }
      out = readSingleValue();
    } catch (StackOverflowError error) {
      throw new SerealException("StackOverflowError: Reached recursion limit during deserialization");
    }
    if (hasChecksum && (encoding == 0 || protocolVersion >= 7) && position != end) {
      throw new SerealException(SerealChecksum.PAYLOAD_LENGTH_MISMATCH);
    }

    return out;
  }

  private void uncompressSnappy() throws SerealException {
    long compressedLength = end - position;
    int pos = protocolVersion == 1 ? position : originalData.start;

    if (encoding == 2) {
      compressedLength = read_varint();
    }
    checkCompressedEnd(compressedLength);
    // snappy-java's native code trusts offset and length: keep them inside the document
    if (position < 0 || position > end || compressedLength < 0 || compressedLength > end - position) {
      throw new SerealException("Snappy compressed data exceeds the available input");
    }
    int len = (int) compressedLength;

    byte[] uncompressed;
    try {
      if (!Snappy.isValidCompressedBuffer(originalData.array, position, len)) {
        throw new SerealException("Invalid snappy data");
      }
      int uncompressedLength = Snappy.uncompressedLength(originalData.array, position, len);
      if (uncompressedLength < 0 || (long) pos + uncompressedLength > this.maxSize) {
        throw new SerealException("The expected uncompressed size is larger than the allowed maximum size");
      }
      uncompressed = new byte[pos + uncompressedLength];
      Snappy.uncompress(originalData.array, position, len, uncompressed, pos);
    } catch (IOException e) {
      throw new SerealException(e);
    }
    this.data = uncompressed;
    this.position = pos;
    this.end = uncompressed.length;
  }

  private void uncompressZlib() throws SerealException {
    if (inflater == null) {
      inflater = new Inflater();
    }
    inflater.reset();

    long uncompressedLength = read_varint();
    if (uncompressedLength > this.maxSize) {
      throw new SerealException("The expected uncompressed size is larger than the allowed maximum size");
    }

    long compressedLength = read_varint();
    checkCompressedEnd(compressedLength);
    if (compressedLength < 0 || compressedLength > end - position) {
      throw new SerealException("Zlib compressed data exceeds the available input");
    }
    inflater.setInput(originalData.array, position, (int) compressedLength);
    try (ByteArrayOutputStream outputStream = new ByteArrayOutputStream()) {
      byte[] buffer = new byte[this.decodeBufferSize];
      while (!inflater.finished()) {
        if (outputStream.size() > this.maxSize) {
          throw new SerealException("The uncompressed size is larger than the allowed maximum size");
        } else if (outputStream.size() > uncompressedLength) {
          throw new SerealException("The uncompressed size is larger than the expected size");
        }
        int count = inflater.inflate(buffer);
        if (count == 0 ) {
          break;
        }
        outputStream.write(buffer, 0, count);
      }
      this.data = outputStream.toByteArray();
    } catch (DataFormatException | IOException e) {
      throw new SerealException(e);
    }
    this.position = 0;
    this.end = this.data.length;
  }

  private void uncompressZstd() throws SerealException {
    long compressedLength = read_varint();
    checkCompressedEnd(compressedLength);
    if (compressedLength < 0 || compressedLength > end - position) {
      throw new SerealException("Zstd compressed data exceeds the available input");
    }
    if (compressedLength == 0) {
      throw new SerealException("Empty zstd compressed data");
    }
    int len = (int) compressedLength;

    byte[] compressedData = Arrays.copyOfRange(originalData.array, position, position + len);
    long decompressedSize;
    try {
      decompressedSize = Zstd.decompressedSize(compressedData);
    } catch (ZstdException e) {
      throw new SerealException(e);
    }

    if (decompressedSize <= 0) {
      throw new SerealException("Invalid zstd frame: unknown or empty decompressed size");
    }
    if (decompressedSize > this.maxSize) {
      throw new SerealException("The expected uncompressed size is larger than the allowed maximum size");
    }
    if (decompressedSize > Integer.MAX_VALUE) {
      throw new SerealException("Decompressed size exceeds integer MAX_VALUE: " + decompressedSize);
    }
    byte[] uncompressed = new byte[(int) decompressedSize];
    long status;
    try {
      status = Zstd.decompress(uncompressed, compressedData);
    } catch (ZstdException e) {
      throw new SerealException(e);
    }
    if (Zstd.isError(status)) {
      throw new SerealException(Zstd.getErrorName(status));
    }
    this.data = uncompressed;
    this.position = 0;
    this.end = uncompressed.length;
  }

  // in a checksummed document the compressed data must end exactly at the payload end
  private void checkCompressedEnd(long compressedLength) throws SerealException {
    if (hasChecksum && compressedLength != payloadEnd - position) {
      throw new SerealException(SerealChecksum.PAYLOAD_LENGTH_MISMATCH);
    }
  }

  /**
   * Decode a Sereal ARRAY tag to a native Java arrya
   *
   * @param length number of items in the array
   * @param track we might need to track since array elements could refer to us
   */
  private Object[] readNativeArray(int length, int track) throws SerealException {
    if (maxNumArrayEntries != 0 && length > maxNumArrayEntries) {
      throw new SerealException("Got input array with " + length + " entries, but the configured maximum is just " + maxNumArrayEntries);
    }
    checkAvailable(length); // every element takes at least one byte

    Object[] out = new Object[length];
    if (track != 0) { // track ourself
      track_stuff(track, out);
    }

    for (int i = 0; i < length; i++) {
      out[i] = readSingleValue();
    }

    return out;
  }

  /**
   * Decode a Sereal ARRAY tag to a native Java List
   *
   * @param length number of items in the list
   * @param track we might need to track since array elements could refer to us
   */
  private List<Object> readList(int length, int track) throws SerealException {

    if (maxNumArrayEntries != 0 && length > maxNumArrayEntries) {
      throw new SerealException("Got input array with " + length + " entries, but the configured maximum is just " + maxNumArrayEntries);
    }
    checkAvailable(length); // every element takes at least one byte

    List<Object> out = typeMapper.makeArray(length);
    if (track != 0) { // track ourself
      track_stuff(track, out);
    }

    for (int i = 0; i < length; i++) {
      out.add(readSingleValue());
    }

    return out;
  }

  /**
   * Reads a byte array, but was called read_binary in C, so for grepping purposes I kept the name
   *
   * <p>For some reason we call them Latin1Strings.
   */
  private byte[] read_binary() throws SerealException {
    int length = readLength();
    if (maxStringLength != 0 && length > maxStringLength) {
      throw new SerealException("Got input string with " + length + " characters, but the configured maximum is just " + maxStringLength);
    }
    checkAvailable(length);
    byte[] out = Arrays.copyOfRange(data, position, position + length);

    position += length;

    return out;
  }

  private Map<String, Object> readMap(int num_keys, int track) throws SerealException {

    if (maxNumMapEntries != 0 && num_keys > maxNumMapEntries) {
      throw new SerealException("Got input hash with " + num_keys + " entries, but the configured maximum is just " + maxNumMapEntries);
    }
    checkAvailable(2L * num_keys); // every key and value takes at least one byte

    Map<String, Object> hash = typeMapper.makeMap((int) num_keys);
    if (track != 0) { // track ourself
      track_stuff(track, hash);
    }

    for (int i = 0; i < num_keys; i++) {
      String key = readString();
      Object val = readSingleValue();
      hash.put(key, val);
    }

    return hash;
  }

  // a count or length, which must fit in an int
  private int readLength() throws SerealException {
    long length = read_varint();
    if (length < 0 || length > Integer.MAX_VALUE) {
      throw new SerealException("Invalid length " + Long.toUnsignedString(length) + " at byte " + position);
    }
    return (int) length;
  }

  private Object get_tracked_item() throws SerealException {
    long offset = read_varint();
    Object item = tracked.get(offset);
    if (item == RefpMap.NOT_FOUND) {
      throw new SerealException("ALIAS to offset " + offset + ", which is not tracked");
    }
    return item;
  }

  // top bit set (0x80) means next byte is 7 bits more more varint; at most 10 bytes
  private long read_varint() throws SerealException {

    long uv = 0;

    for (int lshift = 0; ; lshift += 7) {
      if (position >= end) {
        throw new SerealException("Unexpected end of data at byte " + position);
      }
      if (lshift > 63) {
        throw new SerealException("Varint too long at byte " + position);
      }
      byte b = data[position++];
      uv |= ((long) b & 127) << lshift; // add 7 bits
      if (b >= 0) {
        return uv;
      }
    }
  }

  private Object readSingleValue() throws SerealException {

    checkNoEOD();

    byte tag = data[position++];
    // skip padding iteratively: a long run of PAD tags must not recurse
    while ((byte) (tag & ~SRL_HDR_TRACK_FLAG) == SRL_HDR_PAD) {
      checkNoEOD();
      tag = data[position++];
    }

    int track = 0;
    if ((tag & SRL_HDR_TRACK_FLAG) != 0) {
      tag = (byte) (tag & ~SRL_HDR_TRACK_FLAG);
      track = position - 1 - baseOffset;
    }

    Object out;

    if (tag <= SRL_HDR_POS_HIGH) {
      out = (long) tag;
    } else if (tag <= SRL_HDR_NEG_HIGH) {
      out = (long) (tag - 32);
    } else if ((tag & SRL_HDR_SHORT_BINARY_LOW) == SRL_HDR_SHORT_BINARY_LOW) {
      byte[] short_binary = read_short_binary(tag);
      if (forceJavaStringForByteArrayValues) {
        out = new String(short_binary);
      } else {
        out = preferLatin1 ? new Latin1String(short_binary) : short_binary;
      }
    } else if ((tag & SRL_HDR_HASHREF) == SRL_HDR_HASHREF) {
      depthIncrement();

      Map<String, Object> hash = readMap(tag & 0xf, track);
      if (perlRefs) {
        out = new PerlReference(hash);
      } else {
        out = hash;
      }

      depthDecrement();
    } else if ((tag & SRL_HDR_ARRAYREF) == SRL_HDR_ARRAYREF) {
      depthIncrement();

      Object arr;
      if (useObjectArray) {
        arr = readNativeArray(tag & 0xf, track);
      } else {
        arr = readList(tag & 0xf, track);
      }
      if (perlRefs) {
        out = new PerlReference(arr);
      } else {
        out = arr;
      }

      depthDecrement();
    } else {
      switch (tag) {
        case SRL_HDR_VARINT:
          long l = read_varint();
          if (l >= 0) {
            out = l;
          } else {
            // long int greater than Long.MAX_VALUE wrapped around to negative: return a BigInteger
            byte[] buffer = new byte[8];
            for (int i = 7; i >= 0; --i) {
              buffer[i] = (byte) (l & 0xff);
              l >>= 8;
            }
            out = new BigInteger(1, buffer);
          }
          break;
        case SRL_HDR_ZIGZAG:
          long zz = read_zigzag();
          out = zz;
          break;
        case SRL_HDR_FLOAT:
          checkAvailable(4);
          int floatBits =
              ((int) (data[position + 3] & 0xff) << 24)
                  + ((int) (data[position + 2] & 0xff) << 16)
                  + ((int) (data[position + 1] & 0xff) << 8)
                  + ((int) (data[position] & 0xff) << 0);
          position += 4;
          float f = Float.intBitsToFloat(floatBits);
          out = f;
          break;
        case SRL_HDR_DOUBLE:
          checkAvailable(8);
          long doubleBits =
              ((long) (data[position + 7] & 0xff) << 56)
                  + ((long) (data[position + 6] & 0xff) << 48)
                  + ((long) (data[position + 5] & 0xff) << 40)
                  + ((long) (data[position + 4] & 0xff) << 32)
                  + ((long) (data[position + 3] & 0xff) << 24)
                  + ((long) (data[position + 2] & 0xff) << 16)
                  + ((long) (data[position + 1] & 0xff) << 8)
                  + ((long) (data[position] & 0xff) << 0);
          position += 8;
          double d = Double.longBitsToDouble(doubleBits);
          out = d;
          break;
        case SRL_HDR_TRUE:
          out = true;
          break;
        case SRL_HDR_FALSE:
          out = false;
          break;
        case SRL_HDR_YES:
          checkMinVersion(5, "YES tag requires protocol version 5 or later");
          out = Boolean.TRUE;
          break;
        case SRL_HDR_NO:
          checkMinVersion(5, "NO tag requires protocol version 5 or later");
          out = Boolean.FALSE;
          break;
        case SRL_HDR_FLOAT_128:
          checkMinVersion(5, "FLOAT_128 tag requires protocol version 5 or later");
          checkAvailable(16);
          out = new Float128(Arrays.copyOfRange(data, position, position + 16));
          position += 16;
          break;
        case SRL_HDR_LONG_DOUBLE:
          throw new SerealException(V7Declarations.UNSUPPORTED_LONG_DOUBLE);
        case SRL_HDR_NEG_VARINT:
          checkMinVersion(6, "NEG_VARINT tag requires protocol version 6");
          out = readNegVarint();
          break;
        case SRL_HDR_EXTEND:
          out = readExtend();
          break;
        case SRL_HDR_UNDEF:
          if (preserveUndef) out = new PerlUndef();
          else out = null;
          break;
        case SRL_HDR_CANONICAL_UNDEF:
          if (preserveUndef) out = PerlUndef.CANONICAL;
          else out = null;
          break;
        case SRL_HDR_BINARY:
          byte[] bytes = read_binary();
          if (forceJavaStringForByteArrayValues) {
            out = new String(bytes);
          } else {
            out = preferLatin1 ? new Latin1String(bytes) : bytes;
          }
          break;
        case SRL_HDR_STR_UTF8:
          String utf8 = read_UTF8();
          out = utf8;
          break;
        case SRL_HDR_REFN:
          if (perlRefs) {
            PerlReference refn = new PerlReference(null);
            // track early for weak references
            if (track != 0) { // track ourself
              track_stuff(track, refn);
            }
            depthIncrement();
            refn.setValue(readSingleValue());
            depthDecrement();
            out = refn;
          } else {
            depthIncrement();
            out = readSingleValue();
            depthDecrement();
          }
          break;
        case SRL_HDR_REFP:
          long offset_prev = read_varint();
          Object prv_value = tracked.get(offset_prev);
          if (prv_value == RefpMap.NOT_FOUND) {
            throw new SerealException("REFP to offset " + offset_prev + ", which is not tracked");
          }
          Object prev = perlRefs ? new PerlReference(prv_value) : prv_value;
          out = prev;
          break;
        case SRL_HDR_OBJECT:
        case SRL_HDR_OBJECTV:
        case SRL_HDR_OBJECT_FREEZE:
        case SRL_HDR_OBJECTV_FREEZE:
          if (refuseObjects)
            throw new SerealException(
                String.format(
                    "Encountered object in input, but the 'refuseObject' option is in effect at offset %d of input",
                    position));
          depthIncrement();
          String className = tag == SRL_HDR_OBJECT || tag == SRL_HDR_OBJECT_FREEZE
              ? readString() : readStringCopy(position - 1, true);
          if (tag == SRL_HDR_OBJECT_FREEZE || tag == SRL_HDR_OBJECTV_FREEZE) {
            checkFrozenArguments(protocolVersion, data, position, end);
          }
          Object structure = readSingleValue();
          out = stripObjects ? structure : typeMapper.makeObject(className, structure);
          depthDecrement();
          break;
        case SRL_HDR_COPY:
          depthIncrement();
          Object copy = read_copy();
          depthDecrement();
          out = copy;
          break;
        case SRL_HDR_ALIAS:
          Object value = get_tracked_item();

          if (perlAlias) {
            out = new PerlAlias(value);
          } else {
            out = value;
          }
          break;
        case SRL_HDR_WEAKEN:
          // so the next thing HAS to be a ref (afaict) which means we can track it
          depthIncrement();
          if (perlRefs) {
            PerlReference placeHolder = new PerlReference(null);
            // track early for weak references
            if (track != 0) { // track ourself
              track_stuff(track, placeHolder);
            }
            Object ref = readSingleValue();
            if (!(ref instanceof PerlReference)) {
              throw new SerealException("WEAKEN must be followed by a reference");
            }
            placeHolder.setValue(((PerlReference) ref).getValue());
            WeakReference<PerlReference> wref = new WeakReference<PerlReference>(placeHolder);
            out = wref;
          } else {
            Object ref = readSingleValue();
            // track early for weak references
            if (track != 0) { // track ourself
              track_stuff(track, ref);
            }
            WeakReference<Object> wref = new WeakReference<Object>(ref);
            out = wref;
          }
          depthDecrement();
          break;
        case SRL_HDR_HASH:
          depthIncrement();
          Object hash = readMap(readLength(), track);
          out = hash;
          depthDecrement();
          break;
        case SRL_HDR_ARRAY:
          depthIncrement();
          if (useObjectArray) {
            out = readNativeArray(readLength(), track);
          } else {
            out = readList(readLength(), track);
          }
          depthDecrement();
          break;
        case SRL_HDR_REGEXP:
          Pattern pattern = read_regex();
          out = pattern;
          break;
        default:
          throw new SerealException("Tag not supported: " + tag);
      }
    }

    if (track != 0) { // we double-track arrays ATM (but they just overwrite)
      track_stuff(track, out);
    }

    return out;
  }

  private void checkMinVersion(int version, String message) throws SerealException {
    if (protocolVersion < version) {
      throw new SerealException(message);
    }
  }

  private void checkAvailable(long length) throws SerealException {
    if (length > end - position) {
      throw new SerealException("Unexpected end of data at byte " + end);
    }
  }

  // NEG_VARINT: the magnitude of a negative integer, 1..2^63 (2^63 is Long.MIN_VALUE)
  private long readNegVarint() throws SerealException {
    checkNoEOD();
    long magnitude = read_varint();
    if (magnitude == 0 || Long.compareUnsigned(magnitude, Long.MIN_VALUE) > 0) {
      throw new SerealException("Invalid NEG_VARINT magnitude " + Long.toUnsignedString(magnitude));
    }
    return -magnitude;
  }

  private Object readExtend() throws SerealException {
    checkMinVersion(6, "EXTEND tag requires protocol version 6 or later");
    checkNoEOD();
    int id = data[position++] & 0xff;
    switch (id) {
      case SRL_EXT_DECLARE:
        checkMinVersion(7, "DECLARE tag requires protocol version 7");
        throw new SerealException(V7Declarations.MISPLACED);
      case SRL_EXT_UNDEF_DEADLY:
        if ("die".equals(undefDeadlyPolicy)) {
          throw new SerealException("Encountered UNDEF_DEADLY extended tag");
        }
        if ("warn".equals(undefDeadlyPolicy)) {
          undefDeadlyWarningHandler.accept("Encountered UNDEF_DEADLY extended tag");
        }
        return preserveUndef ? new PerlUndef() : null;
      case SRL_EXT_VSTRING_BINARY:
        return readVString(false);
      case SRL_EXT_VSTRING_UTF8:
        return readVString(true);
      default:
        throw new SerealException("Unknown extended tag ID " + id);
    }
  }

  private PerlVString readVString(boolean utf8) throws SerealException {
    checkNoEOD();
    long length = read_varint();
    if (maxStringLength != 0 && Long.compareUnsigned(length, maxStringLength) > 0) {
      throw new SerealException("Got input string with " + Long.toUnsignedString(length)
          + " characters, but the configured maximum is just " + maxStringLength);
    }
    if (length < 0) {
      throw new SerealException("Unexpected end of data at byte " + end);
    }
    checkAvailable(length);
    if (length == 0) {
      throw new SerealException("Invalid extended VSTRING spelling length");
    }
    int kind = VStrings.classify(data, position, (int) length);
    if (kind == VStrings.INVALID) {
      throw new SerealException("Invalid extended VSTRING spelling");
    }
    if ((kind == VStrings.UTF8) != utf8) {
      throw new SerealException("VSTRING extension ID does not match the decoded string encoding");
    }
    String spelling = new String(data, position, (int) length, charset_latin1);
    position += (int) length;
    return new PerlVString(spelling);
  }

  /**
   * Read a short binary ISO-8859-1 (latin1) string, the lower bits of the tag hold the length
   *
   * @param tag the Sereal SHORT_BINARY_* tag
   */
  private byte[] read_short_binary(byte tag) throws SerealException {
    int length = tag & SRL_MASK_SHORT_BINARY_LEN;
    checkAvailable(length);
    byte[] buf = Arrays.copyOfRange(data, position, position + length);
    position += length;
    return buf;
  }

  /**
   * From the spec: Sometimes it is convenient to be able to reuse a previously emitted sequence in
   * the packet to reduce duplication. For instance a data structure with many hashes with the same
   * keys. The COPY tag is used for this. Its argument is a varint which is the offset of a
   * previously emitted tag, and decoders are to behave as though the tag it references was inserted
   * into the packet stream as a replacement for the COPY tag.
   *
   * <p>Note, that in this case the track flag is not set. It is assumed the decoder can jump back
   * to reread the tag from its location alone.
   *
   * <p>Copy tags are forbidden from referring to another COPY tag, and are also forbidden from
   * referring to anything containing a COPY tag, with the exception that a COPY tag used as a value
   * may refer to an tag that uses a COPY tag for a classname or hash key.
   */
  private Object read_copy() throws SerealException {
    int copyTag = position - 1;
    int originalPosition = copyTarget(copyTag);
    if (inCopy) {
      throw new SerealException("Nested COPY at byte " + copyTag + " inside another COPY");
    }
    int currentPosition = position, currentEnd = end; // remember where we parked

    position = originalPosition;
    // the copied value, including anything nested in it, must precede the COPY tag
    end = copyTag;
    inCopy = true;
    Object copy = readSingleValue();
    inCopy = false;
    end = currentEnd;
    position = currentPosition; // go back to where we were

    return copy;
  }

  /**
   * Re-read the string at a previous offset, for a COPY used as a hash key or class name, and for
   * OBJECTV class names.
   *
   * @param tag position of the COPY or OBJECTV tag
   * @param allowCopyTarget whether the target may itself be a COPY (only for OBJECTV, whose
   *     target is an OBJECT's class name)
   */
  private String readStringCopy(int tag, boolean allowCopyTarget) throws SerealException {
    int originalPosition = copyTarget(tag);
    if (!allowCopyTarget && data[originalPosition] == SRL_HDR_COPY) {
      throw new SerealException("COPY at byte " + tag + " refers to another COPY");
    }
    int currentPosition = position; // remember where we parked

    position = originalPosition;
    String copy = readString();
    position = currentPosition; // go back to where we were

    return copy;
  }

  // read a backreference offset, which must point strictly before the tag at position tag
  private int copyTarget(int tag) throws SerealException {
    long offset = read_varint();
    long target = baseOffset + offset;
    if (offset < 1 || target < firstValuePosition || target >= tag) {
      throw new SerealException("COPY target " + offset + " at byte " + tag + " must precede its own tag");
    }
    return (int) target;
  }

  private String read_UTF8() throws SerealException {
    int length = readLength();
    int originalPosition = position;

    if (maxStringLength != 0 && length > maxStringLength) {
      throw new SerealException("Got input string with " + length + " characters, but the configured maximum is just " + maxStringLength);
    }
    checkAvailable(length);

    position += length;

    return new String(data, originalPosition, length, charset_utf8);
  }

  private long read_zigzag() throws SerealException {

    long n = read_varint();

    return (n >>> 1) ^ (-(n & 1)); // note the unsigned right shift
  }

  private Pattern read_regex() throws SerealException {

    int flags = 0;
    Object str = readSingleValue();
    String regex;
    if (str instanceof CharSequence) {
      regex = ((CharSequence) str).toString();
    } else if (str instanceof byte[]) {
      regex = (new Latin1String((byte[]) str)).toString();
    } else {
      throw new SerealException("Regex has to be built from a char or byte sequence");
    }

    // now read modifiers
    checkNoEOD();
    byte tag = data[position++];
    if ((tag & SRL_HDR_SHORT_BINARY_LOW) == SRL_HDR_SHORT_BINARY_LOW) {
      int length = tag & SRL_MASK_SHORT_BINARY_LEN;
      checkAvailable(length);
      while (length-- > 0) {
        byte value = data[position++];
        switch (value) {
          case 'm':
            flags = flags | Pattern.MULTILINE;
            break;
          case 's':
            flags = flags | Pattern.DOTALL;
            break;
          case 'i':
            flags = flags | Pattern.CASE_INSENSITIVE;
            break;
          case 'x':
            flags = flags | Pattern.COMMENTS;
            break;
          case 'p':
            // ignored
            break;
          default:
            throw new SerealException("Unknown regex modifier: " + value);
        }
      }
    } else {
      throw new SerealException(
          "Expecting SRL_HDR_SHORT_BINARY for modifiers of regexp, got: " + tag);
    }

    try {
      return Pattern.compile(regex, flags);
    } catch (PatternSyntaxException e) {
      throw new SerealException(e);
    }
  }

  static void checkFrozenArguments(int version, byte[] data, int pos, int end) throws SerealException {
    if (version < 2) {
      throw new SerealException("Frozen objects require protocol version 2 or later");
    }
    // FREEZE returns a list. The wire format wraps its arguments in REFN + ARRAY.
    int expected = SRL_HDR_REFN;
    while (pos < end) {
      int tag = data[pos++] & ~SRL_HDR_TRACK_FLAG;
      if (tag == SRL_HDR_PAD) continue;
      if (tag != expected) break;
      if (tag == SRL_HDR_ARRAY) return;
      expected = SRL_HDR_ARRAY;
    }
    throw new SerealException("Expected REFN and ARRAY for the arguments of a frozen object");
  }

  private String readString() throws SerealException {
    checkNoEOD();

    byte tag = data[position++];

    if ((tag & SRL_HDR_SHORT_BINARY_LOW) == SRL_HDR_SHORT_BINARY_LOW) {
      int length = tag & SRL_MASK_SHORT_BINARY_LEN;
      checkAvailable(length);
      String string = new String(data, position, length, charset_latin1);

      position += length;

      return string;
    } else if (tag == SRL_HDR_BINARY) {
      int length = readLength();
      checkAvailable(length);
      String string = new String(data, position, length, charset_latin1);

      position += length;

      return string;
    } else if (tag == SRL_HDR_STR_UTF8) {
      return read_UTF8();
    } else if (tag == SRL_HDR_COPY) {
      return readStringCopy(position - 1, false);
    } else {
      throw new SerealException("Tag " + tag + " is not a string tag");
    }
  }

  /**
   * Set the Sereal data to be decoded.
   * <p>
   * The caller must not modify the data while it is owned by the decoder.
   *
   * @param blob Sereal data to decode.
   */
  public void setData(ByteArray blob) {
    reset();
    originalData = blob;
    data = originalData.array;
    end = originalData.start + originalData.length;
    position = originalData.start;
  }

  /**
   * Set the Sereal data to be decoded.
   * <p>
   * The caller must not modify the data while it is owned by the decoder.
   *
   * @param blob Sereal data to decode.
   */
  public void setData(byte[] blob) {
    reset();
    originalData = new ByteArray(blob);
    data = blob;
    end = blob.length;
    position = 0;
  }

  private void track_stuff(int pos, Object ref) {
    tracked.put(pos, ref);
  }

  private void reset() {
    originalData = null;
    data = null;
    protocolVersion = encoding = -1;
    baseOffset = Integer.MAX_VALUE;
    firstValuePosition = 0;
    userHeaderPosition = userHeaderSize = -1;
    hasChecksum = false;
    payloadStart = payloadEnd = -1;
    resetTracked();
  }

  private void resetTracked() {
    tracked.clear();
  }

  private void depthIncrement() throws SerealException {
    if (recursionDepth++ > maxRecursionDepth) {
      throw new SerealException("Reached recursion limit (" + maxRecursionDepth + ") during deserialization");
    }
  }

  private void depthDecrement() {
    recursionDepth--;
  }

  /**
   * Close the decoder to recycle the resources.
   * <p>
   * Returns the native memory used by inflater explicitly before the garbage collector.
   */
  public void close() {
    if (inflater != null) {
      inflater.end();
      inflater = null;
    }
  }
}
