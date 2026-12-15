package com.apicatalog.tree.io;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assertions.fail;

import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.File;
import java.io.IOException;
import java.io.ObjectInputStream;
import java.io.ObjectOutputStream;
import java.math.BigDecimal;
import java.math.BigInteger;
import java.net.URL;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.HexFormat;
import java.util.List;
import java.util.stream.Stream;

import org.junit.jupiter.api.MethodOrderer.OrderAnnotation;
import org.junit.jupiter.api.TestMethodOrder;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;

import com.apicatalog.tree.io.Tree.Event;
import com.apicatalog.tree.io.Tree.NodeContext;
import com.apicatalog.tree.io.Tree.NodeType;
import com.apicatalog.tree.io.cbor.CborEmitter;
import com.apicatalog.tree.io.cbor.CborParser;

@TestMethodOrder(OrderAnnotation.class)
class CborTest {

    @ParameterizedTest
    @MethodSource({ "resources" })
    void testParser(String name) throws IOException, ClassNotFoundException {

        try (var parser = CborParser.newParser(CborTest.class.getResourceAsStream(name + ".cbor"))) {
            var tree = Tree.read(parser);

            assertEquals(NodeContext.ROOT, parser.context());
            assertNull(parser.nodeType());

            var expected = deserialize(CborTest.class.getResourceAsStream(name + ".bin").readAllBytes());

            var match = Tree.deepEquals(expected, tree);
            assertTrue(match);
        }
    }

    @ParameterizedTest
    @MethodSource({ "resources" })
    void testEmitter(String name) throws IOException, ClassNotFoundException {

        var bos = new ByteArrayOutputStream();

        try (var emitter = new CborEmitter(bos);
                var expected = CborTest.class.getResourceAsStream(name + ".cbor")) {

            var tree = deserialize(CborTest.class.getResourceAsStream(name + ".bin").readAllBytes());

            Tree.write(tree, emitter);

            var expectedCbor = expected.readAllBytes();
            var result = bos.toByteArray();

            if (!Arrays.equals(expectedCbor, result)) {

                System.out.println("Expected:");
                System.out.println(HexFormat.of().formatHex(expectedCbor));
                System.out.println("Result:");
                System.out.println(HexFormat.of().formatHex(result));
                System.out.println();

                fail("Expected CBOR does not match the generated one");
            }
        }
    }

    @ParameterizedTest(name = "{0}")
    @MethodSource("cborTaggedScalars")
    void testParseTaggedScalars(String description, String cbor, List<Long> expetedTags, Object expectedValue)
            throws IOException, ClassNotFoundException {

        try (var parser = CborParser.newParser(new ByteArrayInputStream(HexFormat.of().parseHex(cbor)))) {

            assertEquals(Event.SCALAR, parser.next());
            assertEquals(NodeContext.ROOT, parser.context());
            assertEquals(expetedTags, parser.tags());

            if (expectedValue instanceof Number) {
                assertEquals(NodeType.NUMBER, parser.nodeType());
                assertEquals(expectedValue, parser.numberValue());

            } else if (expectedValue instanceof String) {
                assertEquals(NodeType.STRING, parser.nodeType());
                assertEquals(expectedValue, parser.stringValue());

            } else if (expectedValue instanceof byte[] expectedBytes) {
                assertEquals(NodeType.BINARY, parser.nodeType());
                assertArrayEquals(expectedBytes, parser.binaryValue());

            } else {
                fail();
            }
        }
    }

    @ParameterizedTest(name = "{0}")
    @MethodSource("cborTaggedScalars")
    void testEmitTaggedScalars(String description, String expected, List<Long> tags, Object value)
            throws IOException, ClassNotFoundException {

        var bos = new ByteArrayOutputStream();

        try (var emitter = new CborEmitter(bos)) {

            for (var tag : tags) {
                emitter.tag(tag);
            }

            if (value instanceof Number number) {
                emitter.numberValue(NodeContext.ROOT, number);

            } else if (value instanceof String stringValue) {
                emitter.stringValue(NodeContext.ROOT, stringValue);

            } else if (value instanceof byte[] binaryValue) {
                emitter.binaryValue(NodeContext.ROOT, binaryValue);

            } else {
                fail();
            }
        }

        var result = bos.toByteArray();

        if (!Arrays.equals(HexFormat.of().parseHex(expected), result)) {

            System.out.println("Expected:");
            System.out.println(expected);
            System.out.println("Result:");
            System.out.println(HexFormat.of().formatHex(result));
            System.out.println();

            fail("Expected CBOR does not match the generated one");
        }

    }

    static final Stream<String> resources() throws IOException {
        URL url = CborTest.class.getResource("");

        return Stream.of(new File(url.getPath()).listFiles())
                .filter(File::isFile)
                .map(File::getName)
                .filter(name -> name.endsWith(".cbor"))
                .map(name -> name.substring(0, name.length() - ".cbor".length()))
                .sorted();
    }

    static Stream<Arguments> cborTaggedScalars() {
        return Stream.of(
                Arguments.of(
                        "No Tags",
                        "74323032362d31322d31345432323a30303a30305a",
                        List.of(),
                        "2026-12-14T22:00:00Z"),
                Arguments.of(
                        "Tag 0 - text string",
                        "c074323032362d31322d31345432323a30303a30305a",
                        List.of(0L),
                        "2026-12-14T22:00:00Z"),
                Arguments.of(
                        "Tag 1 - epoch integer",
                        "c11a6553f100",
                        List.of(1L),
                        BigInteger.valueOf(1700000000)),
                Arguments.of(
                        "Tag 24 - embedded CBOR item",
                        "d81842182a",
                        List.of(24L),
                        new byte[] { 0x18, 0x2A }),
                Arguments.of(
                        "Tag 32 - URI",
                        "d8207368747470733a2f2f6578616d706c652e636f6d",
                        List.of(32L),
                        "https://example.com"),
                Arguments.of(
                        "Tag 256 - 2-byte tag wrapping uint 1",
                        "d9010001",
                        List.of(256L),
                        BigInteger.valueOf(1)),
                Arguments.of(
                        "Nested tags - Tag 21 wrapping Tag 32 URI",
                        "d5d8207368747470733a2f2f6578616d706c652e636f6d",
                        List.of(21L, 32L),
                        "https://example.com"));
    }

    static Object deserialize(byte[] bytes) throws IOException, ClassNotFoundException {
        try (var is = new ObjectInputStream(new ByteArrayInputStream(bytes))) {
            return is.readObject();
        }
    }

    static void write(String name, Object value) throws IOException {
        Path out = Path.of(name + ".bin").toAbsolutePath();
        byte[] bytes = serialize(value);
        Files.write(out, bytes);
    }

    static byte[] serialize(Object value) throws IOException {
        var bos = new ByteArrayOutputStream();
        try (var os = new ObjectOutputStream(bos)) {
            os.writeObject(value);
            return bos.toByteArray();
        }
    }

    public static void main(String[] args) throws IOException, ClassNotFoundException {
        var list = List.of(
                // integers: Long if it fits, otherwise BigInteger
                new BigInteger("-9223372036854775809"),
                Long.MIN_VALUE,
                -1L,
                0L,
                0L,
                1L,
                2147483648L,
                Long.MAX_VALUE,
                new BigInteger("9223372036854775808"),
                new BigInteger("1234567890123456789012345678901234567890"),
                // a fraction: BigDecimal, keeping the scale
                new BigDecimal("-1.5"),
                new BigDecimal("-0.0"),
                -0.0,
                new BigDecimal("0.0"),
                new BigDecimal("1.0"),
                new BigDecimal("1.10"),
                // an exponent: BigDecimal, even when the value is integral
                new BigDecimal("1e-3"),
                new BigDecimal("100e-2"),
                new BigDecimal("1e0"),
                new BigDecimal("1.5e1"),
                new BigDecimal("1e3"),
                new BigDecimal("1E3"),
                new BigDecimal("1e+3"),
                // beyond the range of double
                new BigDecimal("1e-400"),
                new BigDecimal("1e400"),
                // beyond the precision of double
                new BigDecimal("0.1000000000000000055511151231257827"),
                new BigDecimal("12345678901234567890.5"));

//        write("unicode-1", "hello");
        write("numeric-values", list);
    }
}
