package com.apicatalog.tree.io.jakarta;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertIterableEquals;

import java.io.BufferedInputStream;
import java.io.BufferedReader;
import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.File;
import java.io.IOException;
import java.io.InputStreamReader;
import java.io.StringReader;
import java.math.BigDecimal;
import java.math.BigInteger;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;
import java.util.stream.Stream;

import org.junit.jupiter.api.MethodOrderer.OrderAnnotation;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.TestMethodOrder;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.MethodSource;

import com.apicatalog.tree.io.Tree;

import jakarta.json.Json;
import jakarta.json.JsonReader;
import jakarta.json.JsonValue;
import jakarta.json.stream.JsonGenerator;
import jakarta.json.stream.JsonGeneratorFactory;
import jakarta.json.stream.JsonParserFactory;

@TestMethodOrder(OrderAnnotation.class)
class JakartaTest {

    final static JsonGeneratorFactory GENERATOR = Json.createGeneratorFactory(
            Map.of(JsonGenerator.PRETTY_PRINTING, true));

    final static JsonParserFactory PARSER = Json.createParserFactory(Map.of());

    @ParameterizedTest
    @MethodSource({ "resources" })
    void testReadWrite(String name) throws IOException {

        Object tree = null;

        try (var parser = newParser(name)) {
            tree = Tree.read(parser);
        }

        var bos = new ByteArrayOutputStream();

        try (var emitter = JakartaEmitter.newEmitter(bos, GENERATOR)) {
            Tree.write(tree, emitter);
        }

        assertEquals(getResource(name), bos.toString());
    }

    @Test
    void testNumbers() throws IOException {

        var numbers = new ArrayList<Number>();

        try (var parser = newParser("numbers/numbers.json")) {
            while (parser.next() != null) {
                if (parser.nodeType() == Tree.NodeType.NUMBER) {
                    numbers.add(parser.numberValue());
                }
            }
        }

        assertIterableEquals(List.of(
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
                new BigDecimal("0.0"),
                new BigDecimal("1.0"),
                new BigDecimal("1.10"),
                // an exponent: BigDecimal, unless the scale is 0, which Jakarta
                // considers integral (see JsonParser#isIntegralNumber())
                new BigDecimal("1e-3"),
                new BigDecimal("100e-2"),
                1L,
                15L,
                new BigDecimal("1e3"),
                new BigDecimal("1E3"),
                new BigDecimal("1e+3"),
                // beyond the range of double
                new BigDecimal("1e-400"),
                new BigDecimal("1e400"),
                // beyond the precision of double
                new BigDecimal("0.1000000000000000055511151231257827"),
                new BigDecimal("12345678901234567890.5")),
                numbers);
    }

    static final Stream<String> resources() {
        return Stream.of(new File(JakartaTest.class.getResource("").getPath()).listFiles())
                .filter(File::isFile)
                .map(File::getName)
                .filter(name -> name.endsWith(".json"));
    }

    static JakartaParser newParser(String name) throws IOException {
        return JakartaParser.newParser(new ByteArrayInputStream(getResource(name).getBytes()), PARSER);
    }

    static String getResource(String name) throws IOException {
        try (BufferedInputStream is = new BufferedInputStream(JakartaTest.class.getResourceAsStream(name))) {
            return new BufferedReader(
                    new InputStreamReader(is, StandardCharsets.UTF_8))
                    .lines()
                    .collect(Collectors.joining("\n"));
        }
    }

    static JsonValue getJsonResource(String name) {
        try (JsonReader reader = Json.createReader(
                JakartaTest.class.getResourceAsStream(name))) {
            return reader.read();
        }
    }

    static JsonValue getJson(String json) {
        try (JsonReader reader = Json.createReader(new StringReader(json))) {
            return reader.read();
        }
    }
}
