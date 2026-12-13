package com.apicatalog.tree.io;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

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
import java.util.HexFormat;
import java.util.List;
import java.util.stream.Stream;

import org.junit.jupiter.api.MethodOrderer.OrderAnnotation;
import org.junit.jupiter.api.TestMethodOrder;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.MethodSource;

import com.apicatalog.tree.io.Tree.NodeContext;
import com.apicatalog.tree.io.cbor.CborEmitter;
import com.apicatalog.tree.io.cbor.CborParser;

@TestMethodOrder(OrderAnnotation.class)
class CborTest {

    @ParameterizedTest
    @MethodSource({ "resources" })
    void testParser(String name) throws IOException, ClassNotFoundException {

        try (var parser = CborParser.newParser(CborTest.class.getResourceAsStream(name + ".cbor"))) {
            var tree = Tree.read(parser);

//            System.out.println("< " + tree);

            assertEquals(NodeContext.ROOT, parser.context());
            assertNull(parser.nodeType());

            var expected = deserialize(CborTest.class.getResourceAsStream(name + ".bin").readAllBytes());
//            System.out.println(": " + expected);

            var match = Tree.deepEquals(expected, tree);
            assertTrue(match);
        }
    }

    @ParameterizedTest
    @MethodSource({ "resources" })
    void testEmitter(String name) throws IOException, ClassNotFoundException {

        var bos = new ByteArrayOutputStream();

        try (var emiter = new CborEmitter(bos);
                var expected = CborTest.class.getResourceAsStream(name + ".cbor")) {

            var tree = deserialize(CborTest.class.getResourceAsStream(name + ".bin").readAllBytes());
//            System.out.println(tree);
            Tree.write(tree, emiter);
            
            var e = expected.readAllBytes();
            var r = bos.toByteArray();
//            System.out.println(HexFormat.of().formatHex(r));
//            System.out.println(HexFormat.of().formatHex(e));
            assertArrayEquals(e, r);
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

        write("numeric-values", list);
//        write("unicode-2", "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaa");
//        
//        write("uint64-5b", 4294967296L);
//        write("nint-1", -1);
//        write("nint-24", -24);
//        write("nint-25", -25);
//        write("nint-256", -256);
//        write("empty-array", List.of());
//        write("empty-map", Map.of());
//        write("array-1", List.of(1, 2, 3));
//        write("array-2", List.of(0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0));
//        
//        var list3 = new ArrayList<>();
//        list3.add(null);
//        list3.addAll(List.of(true, false, "str", 123, -456));
//        
//        
//        write("array-3", list3);
//        var map1 = new LinkedHashMap<String, Integer>();
//        map1.put("a", 1);
//        map1.put("b", 2);
//        write("map-1", map1);
//        
//        var map2 = new LinkedHashMap<String, Integer>();
//        for (int i=0; i < 30; i++) {
//            map2.put("k" + i, i);
//        }
//        
//        write("map-2", map2);
//        write("map-3", Map.of("nested", Map.of("x", List.of(1, 2, Map.of("y", "z")))));
////        
//        @SuppressWarnings("unchecked")
//        var restored =  deserialize(Files.readAllBytes(out));
//        System.out.println(restored.equals(list));
//        System.out.println(restored);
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
}
