package com.booking.sereal;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertThrows;
import static org.junit.Assert.assertTrue;

import java.util.List;
import java.util.Map;
import org.junit.Test;

public class HeaderTest {

	private static final byte[] realSerealDocument = TestUtils.byteArray(
		0x3d, 0xf3, 0x72, 0x6c, 0x04, 0x0a, 0x01, 0x51, 0x66, 0x68, 0x65, 0x61, 0x64, 0x65, 0x72, 0x02, 0x51, 0x64, 0x62, 0x6f, 0x64, 0x79, 0x01
	);
	private static final String largeString = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa";

	private Encoder encoder = new Encoder();
	private Decoder decoder = new Decoder();

	@Test
	public void noHeader() throws SerealException {
		decoder.setData(encoder.write(1).getData());

		assertFalse(decoder.hasHeader());
		assertEquals(0, decoder.headerSize());
		assertEquals(1L, decoder.decode());
	}

	@Test
	public void withSmallHeader() throws SerealException {
		decoder.setData(encoder.write(1, 77).getData());

		assertTrue(decoder.hasHeader());
		assertEquals(2, decoder.headerSize());
		assertEquals(77L, decoder.decodeHeader());
		assertEquals(1L, decoder.decode());
	}

	@Test
	public void withLargerHeader() throws SerealException {
		decoder.setData(encoder.write(1, largeString).getData());

		assertTrue(decoder.hasHeader());
		assertEquals(203, decoder.headerSize());
		assertEquals(largeString, decoder.decodeHeader());
		assertEquals(1L, decoder.decode());
	}

	@Test
	public void repeatedHeaderKeys() throws SerealException {
		for (int version = 2; version <= 7; version++) {
			Encoder encoder = new Encoder(new EncoderOptions().protocolVersion(version));
			for (String key : List.of("item", largeString)) {
				List<Map<String, Long>> records = List.of(Map.of(key, 1L), Map.of(key, 2L));
				decoder.setData(encoder.write(records, records).getData());

				assertEquals(records, decoder.decodeHeader());
				assertEquals(records, decoder.decode());
			}
		}
	}

	@Test
	public void withActualSereal() throws SerealException {
		decoder.setData(realSerealDocument);

		assertTrue(decoder.hasHeader());
		assertEquals(9, decoder.headerSize());

		@SuppressWarnings("unchecked")
		Map header = (Map) decoder.decodeHeader(), body = (Map) decoder.decode();
		assertEquals(2L, header.get("header"));
		assertEquals(1L, body.get("body"));

		assertTrue(decoder.hasHeader());
		assertEquals(9, decoder.headerSize());
	}

	@Test
	public void headerChecksMagicAndMinimumCompressionVersion() {
		assertInvalidHeader(TestUtils.byteArray(0x3d, 0x73, 0x72, 0x6c, 0x03, 0, 1),
			"magic v1 with protocol version 3");
		assertInvalidHeader(TestUtils.byteArray(0x3d, 0xf3, 0x72, 0x6c, 0x02, 0, 1),
			"magic v3 with protocol version 2");
		assertInvalidHeader(TestUtils.byteArray(0x3d, 0x73, 0x72, 0x6c, 0x32, 0, 1),
			"Zlib compression requires protocol version 3");
	}

	private void assertInvalidHeader(byte[] packet, String message) {
		decoder.setData(packet);
		assertTrue(assertThrows(SerealException.class, decoder::hasHeader).getMessage().contains(message));
	}

	@Test
	public void headerOffsetsBeforeAndAfterReadingCompressedBody() throws SerealException {
		for (int version = 2; version <= 7; version++) {
			EncoderOptions.CompressionType compression = version == 2
				? EncoderOptions.CompressionType.SNAPPY : EncoderOptions.CompressionType.ZLIB;
			TokenEncoder writer = new TokenEncoder(new EncoderOptions().protocolVersion(version)
				.compressionType(compression).compressionThreshold(0));
			writer.startHeader();
			writer.startArray(3);
			writer.appendString("metadata");
			int offset = writer.trackOffsetLastValue();
			writer.appendCopy(offset);
			writer.appendRefPrevious(offset);
			writer.endArray();
			writer.endHeader();
			writer.startDocument();
			writer.startArray(2);
			writer.appendString(largeString);
			writer.appendCopy(writer.trackOffsetLastValue());
			writer.endArray();
			writer.endDocument();

			byte[] packet = writer.getData();
			assertTrue((packet[4] & 0x70) != 0);
			byte[] padded = new byte[packet.length + 3];
			System.arraycopy(packet, 0, padded, 3, packet.length);
			decoder.setData(new ByteArray(padded, 3, packet.length));
			assertEquals(List.of("metadata", "metadata", "metadata"), decoder.decodeHeader());
			assertEquals(List.of(largeString, largeString), decoder.decode());
			assertEquals(List.of("metadata", "metadata", "metadata"), decoder.decodeHeader());
			assertEquals(List.of(largeString, largeString), decoder.decode());
		}
	}
}
