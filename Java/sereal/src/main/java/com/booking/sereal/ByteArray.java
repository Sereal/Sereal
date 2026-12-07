package com.booking.sereal;

import java.nio.ByteBuffer;
import java.util.Arrays;

public class ByteArray {
  public byte[] array;
  public int start;
  public int length;

  public ByteArray(byte[] array) {
    this(array, 0, array.length);
  }

  public ByteArray(byte[] array, int length) {
    this(array, 0, length);
  }

  public ByteArray(byte[] array, int start, int length) {
    this.array = array;
    this.start = start;
    this.length = length;
  }

  public ByteArray(ByteBuffer buffer) {
    this(buffer.array(), buffer.limit());
  }

  public void ensure(int size) {
    if (size > array.length) array = Arrays.copyOf(array, size * 3 / 2);
  }

  static long readVarint(byte[] data, int[] cursor, int end) throws SerealException {
    long value = 0;
    int position = cursor[0];
    for (int shift = 0; ; shift += 7) {
      if (position >= end) {
        throw new SerealException("Unexpected end of data at byte " + position);
      }
      int b = data[position++] & 0xff;
      if (shift == 63 && b > 1) {
        throw new SerealException("Varint too long at byte " + (position - 1));
      }
      value |= (long) (b & 0x7f) << shift;
      if (b < 0x80) {
        cursor[0] = position;
        return value;
      }
    }
  }
}
