package com.apicatalog.tree.io.gson;

import static org.junit.jupiter.api.Assertions.assertEquals;

import java.io.BufferedInputStream;
import java.io.BufferedReader;
import java.io.ByteArrayOutputStream;
import java.io.File;
import java.io.IOException;
import java.io.InputStreamReader;
import java.io.StringReader;
import java.nio.charset.StandardCharsets;
import java.util.stream.Collectors;
import java.util.stream.Stream;

import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.MethodSource;

import com.apicatalog.tree.io.Tree;
import com.google.gson.Gson;
import com.google.gson.GsonBuilder;
import com.google.gson.ToNumberPolicy;

class GsonTest {

    final static Gson GSON = new GsonBuilder()
            .setObjectToNumberStrategy(ToNumberPolicy.BIG_DECIMAL)
            .serializeNulls()
            .disableHtmlEscaping()
            .create();

    @ParameterizedTest
    @MethodSource({ "resources" })
    void testReadWrite(String name) throws IOException {

        Object tree = null;

        try (var parser = GsonParser.newParser(new StringReader(getResource(name)), GSON)) {
            tree = Tree.read(parser);
        }

        var bos = new ByteArrayOutputStream();

        try (var emitter = GsonEmitter.newEmitter(bos, GSON)) {
            Tree.write(tree, emitter);
        }

        assertEquals(getResource(name), bos.toString(StandardCharsets.UTF_8));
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
