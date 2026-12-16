package com.apicatalog.tree.io;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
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

        try (var parser = new CborParser(CborTest.class.getResourceAsStream(name + ".cbor"))) {
            var tree = Tree.read(parser);

            assertEquals(NodeContext.ROOT, parser.context());
            assertNull(parser.nodeType());

            var expected = deserialize(CborTest.class.getResourceAsStream(name + ".bin").readAllBytes());

            if (expected instanceof byte[]) {
                assertArrayEquals((byte[]) expected, (byte[]) tree);
                return;
            }

            assertEquals(expected, tree);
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

    @ParameterizedTest
    @MethodSource({ "numbers" })
    void testParseNumber(Number number, String cbor) throws IOException, ClassNotFoundException {

        try (var parser = new CborParser(new ByteArrayInputStream(HexFormat.of().parseHex(cbor)))) {
            var result = Tree.read(parser);

            assertEquals(NodeContext.ROOT, parser.context());
            assertNull(parser.nodeType());

            assertEquals(number, result);
        }
    }

    @ParameterizedTest
    @MethodSource({ "numbers" })
    void testEmitNumber(Number number, String cbor, String type) throws IOException, ClassNotFoundException {

        var bos = new ByteArrayOutputStream();

        try (var emitter = new CborEmitter(bos)) {
            if ("float16".equals(type)) {
                emitter.float16Value(NodeContext.ROOT, (float) number);

            } else {
                emitter.numberValue(NodeContext.ROOT, number);
            }
        }

        var expected = HexFormat.of().parseHex(cbor);
        var result = bos.toByteArray();

        if (!Arrays.equals(expected, result)) {

            System.out.println("Expected:");
            System.out.println(HexFormat.of().formatHex(expected).toUpperCase());
            System.out.println("Result:");
            System.out.println(HexFormat.of().formatHex(result).toUpperCase());
            System.out.println();

            fail("Expected CBOR does not match the generated one");
        }
    }

    @ParameterizedTest(name = "{0}")
    @MethodSource("cborTaggedScalars")
    void testParseTaggedScalars(String description, String cbor, List<Long> expetedTags, Object expectedValue)
            throws IOException, ClassNotFoundException {

        try (var parser = new CborParser(new ByteArrayInputStream(HexFormat.of().parseHex(cbor)))) {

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
                        1700000000),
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
                        1),
                Arguments.of(
                        "Nested tags - Tag 21 wrapping Tag 32 URI",
                        "d5d8207368747470733a2f2f6578616d706c652e636f6d",
                        List.of(21L, 32L),
                        "https://example.com"));
    }

    static Stream<Arguments> numbers() {
        return Stream.of(

                // Unsigned integers: CBOR major type 0

                Arguments.of(0, "00", "uint4"), // Zero
                Arguments.of(1, "01", "uint4"), // Smallest positive integer
                Arguments.of(23, "17", "uint4"), // Largest integer encoded directly in the initial byte
                Arguments.of(24, "1818", "uint8"), // First integer requiring 1 additional byte
                Arguments.of(255, "18FF", "uint8"), // Largest integer encoded using 1 additional byte
                Arguments.of(256, "190100", "uint16"), // First integer requiring 2 additional bytes
                Arguments.of(65535, "19FFFF", "uint16"), // Largest integer encoded using 2 additional bytes
                Arguments.of(65536, "1A00010000", "uint34"), // First integer requiring 4 additional bytes
                Arguments.of(4294967295L, "1AFFFFFFFF", "uint34"), // Largest unsigned 32-bit integer (2^32 - 1)
                Arguments.of(4294967296L, "1B0000000100000000", "uint64"), // First integer requiring 8 additional bytes
                                                                           // (2^32)
                Arguments.of(Long.MAX_VALUE, "1B7FFFFFFFFFFFFFFF", "uint64"), // Largest positive Java long (2^63 - 1)
                Arguments.of(new BigInteger("9223372036854775808"), "1B8000000000000000", "bigint"), // First unsigned
                                                                                                     // integer
                // exceeding Long.MAX_VALUE
                // (2^63)
                Arguments.of(new BigInteger("18446744073709551614"), "1BFFFFFFFFFFFFFFFE", "bigint"), // Second-largest
                                                                                                      // unsigned
                // 64-bit integer
                Arguments.of(new BigInteger("18446744073709551615"), "1BFFFFFFFFFFFFFFFF", "bigint"), // Largest
                                                                                                      // unsigned 64-bit
                // integer (2^64 - 1)

                // Negative integers: CBOR major type 1
                // CBOR encodes the argument as -1 - value.

                Arguments.of(-1, "20", "uint4"), // -1
                Arguments.of(-2, "21", "uint4"), // -2
                Arguments.of(-23, "36", "uint4"), // -23
                Arguments.of(-24, "37", "uint8"), // Smallest negative integer encoded directly
                Arguments.of(-25, "3818", "uint8"), // First negative integer requiring 1 additional byte
                Arguments.of(-256, "38FF", "uint16"), // Largest negative argument encoded using 1 additional byte
                Arguments.of(-257, "390100", "uint16"), // First negative integer requiring 2 additional bytes
                Arguments.of(-65536, "39FFFF", "uint32"), // Largest negative argument encoded using 2 additional bytes
                Arguments.of(-65537, "3A00010000", "uint32"), // First negative integer requiring 4 additional bytes
                Arguments.of(Long.MIN_VALUE, "3B7FFFFFFFFFFFFFFF", "uint64"), // Smallest Java long (-2^63)
                Arguments.of(BigInteger.ONE.shiftLeft(64).negate(), "3BFFFFFFFFFFFFFFFF", "bigint"), // -2^64; smallest
                                                                                                     // value
                // representable by major
                // type 1

                // Positive bignums: CBOR tag 2
                // The byte string contains the unsigned big-endian magnitude.

                Arguments.of(BigInteger.ONE.shiftLeft(64), "C249010000000000000000", "bigint"), // 2^64; first positive
                                                                                                // bignum
                Arguments.of(BigInteger.ONE.shiftLeft(64).add(BigInteger.ONE), "C249010000000000000001", "bigint"), // 2^64
                                                                                                                    // +
                                                                                                                    // 1
                Arguments.of(BigInteger.ONE.shiftLeft(72).subtract(BigInteger.ONE), "C249FFFFFFFFFFFFFFFFFF", "bigint"), // 2^72
                                                                                                                         // -
                // 1
                Arguments.of(BigInteger.ONE.shiftLeft(72), "C24A01000000000000000000", "bigint"), // 2^72; first
                                                                                                  // magnitude
                // requiring 10 bytes
                Arguments.of(BigInteger.ONE.shiftLeft(72).add(BigInteger.ONE), "C24A01000000000000000001", "bigint"), // 2^72
                                                                                                                      // +
                                                                                                                      // 1
                Arguments.of(BigInteger.ONE.shiftLeft(128).subtract(BigInteger.ONE),
                        "C250FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFF", "bigint"), // 2^128 - 1
                Arguments.of(BigInteger.ONE.shiftLeft(128), "C2510100000000000000000000000000000000", "bigint"), // 2^128
                Arguments.of(BigInteger.ONE.shiftLeft(128).add(BigInteger.ONE),
                        "C2510100000000000000000000000000000001", "bigint"), // 2^128 + 1
                Arguments.of(BigInteger.ONE.shiftLeft(256).subtract(BigInteger.ONE),
                        "C25820FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFF", "bigint"), // 2^256 -
                                                                                                             // 1
                Arguments.of(BigInteger.ONE.shiftLeft(256),
                        "C25821010000000000000000000000000000000000000000000000000000000000000000", "bigint"), // 2^256
                Arguments.of(BigInteger.ONE.shiftLeft(256).add(BigInteger.ONE),
                        "C25821010000000000000000000000000000000000000000000000000000000000000001", "bigint"), // 2^256
                                                                                                               // + 1

                // Negative bignums: CBOR tag 3
                // The byte string contains the unsigned magnitude -1 - value.

                Arguments.of(BigInteger.ONE.shiftLeft(64).negate().subtract(BigInteger.ONE), "C349010000000000000000",
                        "bigint"), // -2^64
                // -
                // 1
                Arguments.of(BigInteger.ONE.shiftLeft(64).negate().subtract(BigInteger.TWO), "C349010000000000000001",
                        "bigint"), // -2^64
                // -
                // 2
                Arguments.of(BigInteger.ONE.shiftLeft(72).negate(), "C349FFFFFFFFFFFFFFFFFF", "bigint"), // -2^72
                Arguments.of(BigInteger.ONE.shiftLeft(72).negate().subtract(BigInteger.ONE),
                        "C34A01000000000000000000", "bigint"), // -2^72 - 1
                Arguments.of(BigInteger.ONE.shiftLeft(72).negate().subtract(BigInteger.TWO),
                        "C34A01000000000000000001", "bigint"), // -2^72 - 2
                Arguments.of(BigInteger.ONE.shiftLeft(128).negate().add(BigInteger.ONE),
                        "C350FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFE", "bigint"), // -2^128 + 1
                Arguments.of(BigInteger.ONE.shiftLeft(128).negate(), "C350FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFF", "bigint"), // -2^128
                Arguments.of(BigInteger.ONE.shiftLeft(128).negate().subtract(BigInteger.ONE),
                        "C3510100000000000000000000000000000000", "bigint"), // -2^128 - 1
                Arguments.of(BigInteger.ONE.shiftLeft(256).negate().add(BigInteger.ONE),
                        "C35820FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFE", "bigint"), // -2^256 +
                                                                                                             // 1
                Arguments.of(BigInteger.ONE.shiftLeft(256).negate(),
                        "C35820FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFF", "bigint"), // -2^256
                Arguments.of(BigInteger.ONE.shiftLeft(256).negate().subtract(BigInteger.ONE),
                        "C35821010000000000000000000000000000000000000000000000000000000000000000", "bigint"), // -2^256
                                                                                                               // - 1

                // Decimal fractions: CBOR tag 4
                // Encoded as [exponent, mantissa].
                // Value = mantissa * 10^exponent.

                Arguments.of(new BigDecimal("0"), "C4820000", "decimal"), // 0 * 10^0
                Arguments.of(new BigDecimal("0.0"), "C4822000", "decimal"), // 0 * 10^-1
                Arguments.of(new BigDecimal("0.00"), "C4822100", "decimal"), // 0 * 10^-2
                Arguments.of(new BigDecimal("1.5"), "C482200F", "decimal"), // 15 * 10^-1
                Arguments.of(new BigDecimal("-1.5"), "C482202E", "decimal"), // -15 * 10^-1
                Arguments.of(new BigDecimal("12.34"), "C482211904D2", "decimal"), // 1234 * 10^-2
                Arguments.of(new BigDecimal("12300"), "C4820019300C", "decimal"), // 12300 * 10^0
                Arguments.of(new BigDecimal("0.000001"), "C4822501", "decimal"), // 1 * 10^-6
                Arguments.of(new BigDecimal("1E+100"), "C482186401", "decimal"), // 1 * 10^100
                Arguments.of(new BigDecimal("1E-100"), "C482386301", "decimal"), // 1 * 10^-100

                // Float16: CBOR additional information 25 (IEEE 754 binary16)

                Arguments.of(0.0f, "F90000", "float16"), // Positive zero
                Arguments.of(-0.0f, "F98000", "float16"), // Negative zero
                Arguments.of(1.0f, "F93C00", "float16"), // Positive one
                Arguments.of(-1.0f, "F9BC00", "float16"), // Negative one
                Arguments.of(2.0f, "F94000", "float16"), // Positive two
                Arguments.of(0.5f, "F93800", "float16"), // One half
                Arguments.of(65504.0f, "F97BFF", "float16"), // Largest finite binary16 value
                Arguments.of(0.00006103515625f, "F90400", "float16"), // Smallest positive normal binary16 value (2^-14)
                Arguments.of(5.960464477539063e-8f, "F90001", "float16"), // Smallest positive subnormal binary16 value
                                                                          // (2^-24)
                Arguments.of(Float.POSITIVE_INFINITY, "F97C00", "float16"), // Positive infinity
                Arguments.of(Float.NEGATIVE_INFINITY, "F9FC00", "float16"), // Negative infinity
                Arguments.of(Float.NaN, "F97E00", "float16"), // NaN

                // Float32: CBOR additional information 26 (IEEE 754 binary32)

                Arguments.of(0.0f, "FA00000000", "float32"), // Positive zero
                Arguments.of(-0.0f, "FA80000000", "float32"), // Negative zero
                Arguments.of(1.1f, "FA3F8CCCCD", "float32"), // 1.1 as binary32
                Arguments.of(-1.1f, "FABF8CCCCD", "float32"), // -1.1 as binary32
                Arguments.of(0.1f, "FA3DCCCCCD", "float32"), // 0.1 as binary32
                Arguments.of(0.5f, "FA3F000000", "float32"), // One half
                Arguments.of(65504.0f, "FA477FE000", "float32"), // Largest finite binary16 value
                Arguments.of(0.00006103515625f, "FA38800000", "float32"), // Smallest positive normal binary16 value
                                                                          // (2^-14)
                Arguments.of(5.960464477539063e-8f, "FA33800000", "float32"), // Smallest positive subnormal binary16
                                                                              // value (2^-24)
                Arguments.of(Float.MIN_VALUE, "FA00000001", "float32"), // Smallest positive subnormal binary32 value
                Arguments.of(Float.MIN_NORMAL, "FA00800000", "float32"), // Smallest positive normal binary32 value
                Arguments.of(Float.MAX_VALUE, "FA7F7FFFFF", "float32"), // Largest finite binary32 value
                Arguments.of(Float.POSITIVE_INFINITY, "FA7F800000", "float32"), // Positive infinity
                Arguments.of(Float.NEGATIVE_INFINITY, "FAFF800000", "float32"), // Negative infinity
                Arguments.of(Float.NaN, "FA7FC00000", "float32"), // NaN

                // Float64: CBOR additional information 27 (IEEE 754 binary64)

                Arguments.of(0.0d, "FB0000000000000000", "float64"), // Positive zero
                Arguments.of(-0.0d, "FB8000000000000000", "float64"), // Negative zero
                Arguments.of(0.1d, "FB3FB999999999999A", "float64"), // 0.1 as binary64
                Arguments.of(-0.1d, "FBBFB999999999999A", "float64"), // -0.1 as binary64
                Arguments.of(1.1d, "FB3FF199999999999A", "float64"), // 1.1 as binary64
                Arguments.of(-1.1d, "FBBFF199999999999A", "float64"), // -1.1 as binary64
                Arguments.of(Double.MIN_VALUE, "FB0000000000000001", "float64"), // Smallest positive subnormal binary64
                                                                                 // value
                Arguments.of(Double.MIN_NORMAL, "FB0010000000000000", "float64"), // Smallest positive normal binary64
                                                                                  // value
                Arguments.of(Double.MAX_VALUE, "FB7FEFFFFFFFFFFFFF", "float64"), // Largest finite binary64 value
                Arguments.of(Double.POSITIVE_INFINITY, "FB7FF0000000000000", "float64"), // Positive infinity
                Arguments.of(Double.NEGATIVE_INFINITY, "FBFFF0000000000000", "float64"), // Negative infinity
                Arguments.of(Double.NaN, "FB7FF8000000000000", "float64") // NaN
        );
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

//
//    public static void main(String[] args) throws IOException, ClassNotFoundException {
//        var list = List.of(
//                // integers: Long if it fits, otherwise BigInteger
//                new BigInteger("-9223372036854775809"),
//                Long.MIN_VALUE,
//                -1L,
//                0L,
//                0L,
//                1L,
//                2147483648L,
//                Long.MAX_VALUE,
//                new BigInteger("9223372036854775808"),
//                new BigInteger("1234567890123456789012345678901234567890"),
//                // a fraction: BigDecimal, keeping the scale
//                new BigDecimal("-1.5"),
//                new BigDecimal("-0.0"),
//                -0.0,
//                new BigDecimal("0.0"),
//                new BigDecimal("1.0"),
//                new BigDecimal("1.10"),
//                // an exponent: BigDecimal, even when the value is integral
//                new BigDecimal("1e-3"),
//                new BigDecimal("100e-2"),
//                new BigDecimal("1e0"),
//                new BigDecimal("1.5e1"),
//                new BigDecimal("1e3"),
//                new BigDecimal("1E3"),
//                new BigDecimal("1e+3"),
//                // beyond the range of double
//                new BigDecimal("1e-400"),
//                new BigDecimal("1e400"),
//                // beyond the precision of double
//                new BigDecimal("0.1000000000000000055511151231257827"),
//                new BigDecimal("12345678901234567890.5"));
//
////        write("unicode-1", "hello");
//        write("numeric-values", list);
//    }
}
