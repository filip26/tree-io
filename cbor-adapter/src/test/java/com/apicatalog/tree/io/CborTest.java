package com.apicatalog.tree.io;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;

import java.io.ByteArrayOutputStream;
import java.io.File;
import java.io.IOException;
import java.net.URL;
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
    void testReadWrite(String name) throws IOException {

        Object tree;

        try (var parser = CborParser.newParser(CborTest.class.getResourceAsStream(name))) {
            tree = Tree.read(parser);

            System.out.println(tree);

            assertEquals(NodeContext.ROOT, parser.context());
            assertNull(parser.nodeType());
        }

        var bos = new ByteArrayOutputStream();

        try (var emiter = new CborEmitter(bos); var expected = CborTest.class.getResourceAsStream(name)) {
            Tree.write(tree, emiter);
            assertArrayEquals(expected.readAllBytes(), bos.toByteArray());
        }
    }

    @ParameterizedTest
    @MethodSource({ "resources" })
    void testParse(String name) throws IOException {

        try (var parser = CborParser.newParser(CborTest.class.getResourceAsStream(name))) {
            var tree = Tree.read(parser);

            System.out.println(tree);

            assertEquals(NodeContext.ROOT, parser.context());
            assertNull(parser.nodeType());
        }

//        var tree = PARSER.parse(CborTest.class.getResourceAsStream(name));
//
//        var match = TreeComparison.deepEquals(
//                new Tree(
//                        getCborResource(name),
//                        CborAdapter.instance()),
//                tree);
//
//        assertTrue(match);
    }

    static final Stream<String> resources() throws IOException {
        URL url = CborTest.class.getResource("");

        return Stream.of(new File(url.getPath()).listFiles())
                .filter(File::isFile)
                .map(File::getName)
                .filter(name -> name.endsWith(".cbor"))
                .sorted();
    }

}
