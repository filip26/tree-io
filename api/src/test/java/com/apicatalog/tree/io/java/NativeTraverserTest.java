package com.apicatalog.tree.io.java;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;

import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.File;
import java.io.IOException;
import java.io.ObjectInputStream;
import java.io.ObjectOutputStream;
import java.net.URL;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.HexFormat;
import java.util.stream.Stream;

import org.junit.jupiter.api.MethodOrderer.OrderAnnotation;
import org.junit.jupiter.api.TestMethodOrder;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.MethodSource;

import com.apicatalog.tree.io.Tree;

@TestMethodOrder(OrderAnnotation.class)
class NativeTraverserTest {

    @ParameterizedTest
    @MethodSource({ "resources" })
    void testTraversal(String name) throws IOException, ClassNotFoundException {

        var result = new StringBuilder();

        try (var is = new ObjectInputStream(NativeTraverser.class.getResourceAsStream(name + ".bin"))) {
            var traverser = new NativeTraverser(is.readObject());

            while (traverser.hasNext()) {

                var event = traverser.next();

                result.append(event).append(',')
                        .append(traverser.context()).append(',')
                        .append(traverser.nodeType()).append(',');
                if (Tree.isScalar(traverser.node())) {
                    if (traverser.node() instanceof byte[] binary) {
                        result.append("0x").append(HexFormat.of().formatHex(binary));
                    } else {
                        result.append(traverser.node());
                    }
                } else {
                    result.append(traverser.dimension());
                }
                result.append('\n');
            }
        }

        try (var out = NativeTraverser.class.getResourceAsStream(name + ".txt")) {

            if (out == null) {
                System.out.println("Expected:");
                System.out.println(result.toString());
                assertNotNull(out);
            }

            var expected = new String(out.readAllBytes(), StandardCharsets.UTF_8);

            assertEquals(expected, result.toString());
        }

    }

    static final Stream<String> resources() throws IOException {
        URL url = NativeTraverserTest.class.getResource("");

        return Stream.of(new File(url.getPath()).listFiles())
                .filter(File::isFile)
                .map(File::getName)
                .filter(name -> name.endsWith(".bin"))
                .map(name -> name.substring(0, name.length() - ".bin".length()))
                .sorted();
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
