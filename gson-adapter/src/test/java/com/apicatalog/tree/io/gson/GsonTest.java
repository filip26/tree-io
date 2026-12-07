package com.apicatalog.tree.io.gson;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;

import java.io.BufferedInputStream;
import java.io.BufferedReader;
import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.File;
import java.io.IOException;
import java.io.InputStreamReader;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;
import java.util.stream.Stream;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.EnumSource;
import org.junit.jupiter.params.provider.MethodSource;

import com.apicatalog.tree.io.Tree;
import com.google.gson.Gson;
import com.google.gson.GsonBuilder;
import com.google.gson.Strictness;
import com.google.gson.ToNumberPolicy;
import com.google.gson.stream.MalformedJsonException;

class GsonTest {

    @ParameterizedTest
    @MethodSource({ "resources" })
    void testReadWrite(String name) throws IOException {
        var json = getResource(name);
        // compare parsed trees: Gson may escape characters differently, e.g.
        // writes non-BMP characters as raw UTF-8 instead of surrogate escapes
        assertEquals(read(json), read(roundTrip(json)));
    }

    static final String NUMBERS = """
            [1, -0, 1.0, 1e3, 1.5, 9223372036854775807, 9223372036854775808,
             -9223372036854775809, 9007199254740993.0,
             0.1000000000000000055511151231257827, 12345678901234567890.5]
            """;

    @Test
    void testDefaultNumbersMatchGson() throws IOException {
        assertEquals(
                new Gson().fromJson(NUMBERS, Object.class),
                readNumbers(GsonParser.newParser(in(NUMBERS))));
    }

    @ParameterizedTest
    @EnumSource(ToNumberPolicy.class)
    void testNumbersMatchGson(ToNumberPolicy policy) throws IOException {
        var gson = new GsonBuilder().setObjectToNumberStrategy(policy).create();
        assertEquals(
                gson.fromJson(NUMBERS, Object.class),
                readNumbers(GsonParser.newParser(in(NUMBERS), gson)));
    }

    @Test
    void testDefaultStrictness() {
        assertThrows(MalformedJsonException.class, () -> read("{'a':1}"));
    }

    @Test
    void testLenient() throws IOException {
        var gson = new GsonBuilder().setStrictness(Strictness.LENIENT).create();
        try (var parser = GsonParser.newParser(in("{'a':1}"), gson)) {
            assertEquals(read("{\"a\":1}"), Tree.read(parser));
        }
    }

    static final Map<String, Object> TREE = new LinkedHashMap<>();

    static {
        TREE.put("a", null);
        TREE.put("b", Arrays.asList(1L, null, 1.5));
        TREE.put("html", "<b>&'=</b>");
    }

    @Test
    void testDefaultEmitter() throws IOException {
        assertEquals(
                "{\"a\":null,\"b\":[1,null,1.5],\"html\":\"<b>&'=</b>\"}",
                write(TREE, GsonEmitter::newEmitter));
    }

    static Stream<Gson> gsons() {
        return Stream.of(
                new Gson(),
                new GsonBuilder().serializeNulls().disableHtmlEscaping().create(),
                new GsonBuilder().setPrettyPrinting().generateNonExecutableJson().create());
    }

    @ParameterizedTest
    @MethodSource("gsons")
    void testEmitterMatchesGson(Gson gson) throws IOException {
        assertEquals(gson.toJson(TREE), write(TREE, os -> GsonEmitter.newEmitter(os, gson)));
    }

    interface EmitterFactory {
        GsonEmitter create(ByteArrayOutputStream os) throws IOException;
    }

    static String write(Object tree, EmitterFactory factory) throws IOException {
        var bos = new ByteArrayOutputStream();
        try (var emitter = factory.create(bos)) {
            Tree.write(tree, emitter);
        }
        return bos.toString(StandardCharsets.UTF_8);
    }

    static List<Number> readNumbers(GsonParser parser) throws IOException {
        var numbers = new ArrayList<Number>();
        try (parser) {
            Tree.Event event;
            while ((event = parser.next()) != null) {
                if (event == Tree.Event.SCALAR) {
                    numbers.add(parser.numberValue());
                }
            }
        }
        return numbers;
    }

    static ByteArrayInputStream in(String json) {
        return new ByteArrayInputStream(json.getBytes(StandardCharsets.UTF_8));
    }

    static Object read(String json) throws IOException {
        try (var parser = GsonParser.newParser(in(json))) {
            return Tree.read(parser);
        }
    }

    static String roundTrip(String json) throws IOException {
        return write(read(json), GsonEmitter::newEmitter);
    }

    static final Stream<String> resources() {
        return Stream.of(new File(GsonTest.class.getResource("").getPath()).listFiles())
                .filter(File::isFile)
                .map(File::getName)
                .filter(name -> name.endsWith(".json"));
    }

    static String getResource(String name) throws IOException {
        try (BufferedInputStream is = new BufferedInputStream(GsonTest.class.getResourceAsStream(name))) {
            return new BufferedReader(
                    new InputStreamReader(is, StandardCharsets.UTF_8))
                    .lines()
                    .collect(Collectors.joining("\n"));
        }
    }
}
