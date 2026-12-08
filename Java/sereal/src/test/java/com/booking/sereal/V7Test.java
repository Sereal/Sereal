package com.booking.sereal;

import static com.booking.sereal.TestUtils.hex;
import static org.junit.Assert.assertArrayEquals;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertThrows;
import static org.junit.Assert.assertTrue;

import com.booking.sereal.EncoderOptions.CompressionType;
import java.util.List;
import org.junit.Test;

public class V7Test {
  @Test
  public void portableFloatWireBytes() throws SerealException {
    byte[] quad = hex("0000000000000000000000000000ff3f");
    byte[] wire = hex("3df3726c0700282b03220000c03f23000000000000044038"
        + "0000000000000000000000000000ff3f");
    List<Object> values = List.of(1.5f, 2.5d, new Float128(quad));
    Encoder encoder = new Encoder(new EncoderOptions().protocolVersion(7));
    assertArrayEquals(wire, encoder.write(values).getData());

    Decoder decoder = new Decoder();
    decoder.setData(wire);
    assertEquals(values, decoder.decode());

    TokenDecoder token = new TokenDecoder();
    token.setData(wire);
    token.prepareDecodeBody();
    assertEquals(SerealToken.REFN, token.nextToken());
    assertEquals(SerealToken.ARRAY_START, token.nextToken());
    assertEquals(SerealToken.FLOAT, token.nextToken());
    assertEquals(1.5f, token.floatValue(), 0);
    assertEquals(SerealToken.DOUBLE, token.nextToken());
    assertEquals(2.5d, token.doubleValue(), 0);
    assertEquals(SerealToken.FLOAT128, token.nextToken());
    assertEquals(SerealToken.ARRAY_END, token.nextToken());
    assertEquals(SerealToken.END, token.nextToken());
  }

  @Test
  public void checksummedZstdFromTokenEncoder() throws SerealException {
    byte[] key = V6Vectors.key();
    EncoderOptions options = new EncoderOptions().protocolVersion(7).checksumV2Key(key)
        .compressionType(CompressionType.ZSTD).compressionThreshold(0);
    TokenEncoder encoder = new TokenEncoder(options);
    encoder.startDocument();
    encoder.startArray(64);
    for (int i = 0; i < 64; i++) {
      encoder.appendDouble(2.5);
    }
    encoder.endArray();
    encoder.endDocument();
    byte[] wire = encoder.getData();
    assertEquals(0xc7, wire[4] & 0xff);
    assertTrue(SerealChecksum.validateChecksum(wire, key));

    TokenDecoder token = new TokenDecoder(new DecoderOptions().checksumV2Key(key));
    token.setData(wire);
    token.prepareDecodeBody();
    assertEquals(SerealToken.REFN, token.nextToken());
    assertEquals(SerealToken.ARRAY_START, token.nextToken());
    for (int i = 0; i < 64; i++) {
      assertEquals(SerealToken.DOUBLE, token.nextToken());
      assertEquals(2.5, token.doubleValue(), 0);
    }
    assertEquals(SerealToken.ARRAY_END, token.nextToken());
    assertEquals(SerealToken.END, token.nextToken());
  }

  @Test
  public void declarationPrefixKeepsOffsets() throws SerealException {
    byte[] wire = hex("3df3726c07003e01030102104261782f08");
    Decoder decoder = new Decoder();
    decoder.setData(wire);
    List<?> values = (List<?>) decoder.decode();
    assertArrayEquals(new byte[] {'x'}, (byte[]) values.get(0));
    assertArrayEquals(new byte[] {'x'}, (byte[]) values.get(1));

    TokenDecoder token = new TokenDecoder();
    token.setData(wire);
    token.prepareDecodeBody();
    assertThrows(SerealException.class, () -> token.startSubDecode(1));
    assertEquals(SerealToken.REFN, token.nextToken());
    assertEquals(SerealToken.ARRAY_START, token.nextToken());
    assertEquals(SerealToken.BINARY, token.nextToken());
    assertEquals(SerealToken.COPY, token.nextToken());
    assertEquals(8, token.backreferenceOffset());
  }

  @Test
  public void rejectsMisplacedAndUnsupportedDeclarations() throws SerealException {
    Decoder decoder = new Decoder();
    TokenDecoder token = new TokenDecoder();
    for (String packet : List.of(
        "3df3726c07003e010302021001",
        "3df3726c07003e0103017f1001",
        "3df3726c07003e01030102103e010301021001")) {
      decoder.setData(hex(packet));
      assertThrows(SerealException.class, decoder::decode);
      token.setData(hex(packet));
      assertThrows(SerealException.class, token::prepareDecodeBody);
    }
    for (String packet : List.of(
        "3df3726c0700be010301021001",
        "3df3726c07003e01030102102f01",
        "3df3726c07003e01030102102400000000000000000000000000000000")) {
      decoder.setData(hex(packet));
      assertThrows(SerealException.class, decoder::decode);
      token.setData(hex(packet));
      token.prepareDecodeBody();
      assertThrows(SerealException.class, token::nextToken);
    }
    byte[] header = hex("3df3726c0708013e01030102100101");
    decoder.setData(header);
    assertThrows(SerealException.class, decoder::decodeHeader);
    token.setData(header);
    token.prepareDecodeHeader();
    assertThrows(SerealException.class, token::nextToken);
  }
}
