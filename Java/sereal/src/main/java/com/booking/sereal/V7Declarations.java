package com.booking.sereal;

final class V7Declarations {
  static final String MISPLACED = "Declaration outside the document body prefix";
  static final String UNSUPPORTED_LONG_DOUBLE = "Native LONG_DOUBLE is unsupported";

  private V7Declarations() {}

  private static boolean startsDeclaration(byte[] data, int position, int end) {
    return end - position >= 2 && data[position] == SerealHeader.SRL_HDR_EXTEND
        && data[position + 1] == SerealHeader.SRL_EXT_DECLARE;
  }

  // The JVM has no LONG_DOUBLE type. Accept a known declaration prefix so
  // portable values can be decoded, and reject native values in the reader.
  static int rootPosition(byte[] data, int position, int end) throws SerealException {
    if (!startsDeclaration(data, position, end)) {
      return position;
    }
    int[] cursor = {position + 2};
    long length = ByteArray.readVarint(data, cursor, end);
    if (length < 0 || length > end - cursor[0]) {
      throw new SerealException("Invalid declaration length");
    }
    int declarationEnd = cursor[0] + (int) length;
    long kind = ByteArray.readVarint(data, cursor, declarationEnd);
    if (kind != 1) {
      throw new SerealException("Unknown declaration kind " + Long.toUnsignedString(kind));
    }
    if (declarationEnd - cursor[0] != 2 || data[declarationEnd - 1] == 0) {
      throw new SerealException("Invalid LONG_DOUBLE descriptor");
    }
    int format = data[cursor[0]] & 0x7f;
    if (format < 1 || format > 4) {
      throw new SerealException(UNSUPPORTED_LONG_DOUBLE);
    }
    if (startsDeclaration(data, declarationEnd, end)) {
      throw new SerealException("Duplicate LONG_DOUBLE declaration");
    }
    return declarationEnd;
  }
}
