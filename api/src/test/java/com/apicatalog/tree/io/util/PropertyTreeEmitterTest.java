package com.apicatalog.tree.io.util;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.math.BigDecimal;
import java.math.BigInteger;
import java.util.Arrays;
import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.Test;

import com.apicatalog.tree.io.Tree;
import com.apicatalog.tree.io.java.NativeComposer;

class PropertyTreeEmitterTest {

    @Test
    void testNullStringProperty() {
        var composer = new NativeComposer<Map<String, Object>>();

        assertThrows(NullPointerException.class, () ->

        Tree.newPropertyTree(composer).beginMap()
                .nullEntry("email")
                .entry("name", (String) null)
                .nullEntry("address")
                .endMap());
    }

    @Test
    void testNullBigIntegerProperty() {
        var composer = new NativeComposer<Map<String, Object>>();

        assertThrows(NullPointerException.class, () ->

        Tree.newPropertyTree(composer).beginMap()
                .nullEntry("email")
                .entry("phone", (BigInteger) null)
                .entry("name", "Alice")
                .nullEntry("address")
                .endMap());
    }

    @Test
    void testNullBigDecimalProperty() {
        var composer = new NativeComposer<Map<String, Object>>();

        assertThrows(NullPointerException.class, () ->

        Tree.newPropertyTree(composer).beginMap()
                .nullEntry("email")
                .entry("phone", (BigDecimal) null)
                .entry("name", "Alice")
                .nullEntry("address")
                .endMap());
    }

    @Test
    void testExplicitNullProperty() {
        var composer = new NativeComposer<Map<String, Object>>();

        Tree.newPropertyTree(composer).beginMap()
                .nullEntry("email")
                .entry("name", "Alice")
                .nullEntry("address")
                .endMap();

        var result = composer.compose();
        assertTrue(result.containsKey("email"));
        assertNull(result.get("email"));
        assertEquals(3, result.size());
        assertEquals("Alice", result.get("name"));
        assertTrue(result.containsKey("address"));
        assertNull(result.get("address"));
    }

    @Test
    void testNullElementsPreservePositions() {
        var composer = new NativeComposer<List<String>>();

        Tree.newPropertyTree(composer).beginSequence()
                .nullElement()
                .element("a")
                .nullElement()
                .element("b")
                .endSequence();

        assertEquals(Arrays.asList(null, "a", null, "b"), composer.compose());
    }

    @Test
    void testNullKeysRejectedBeforeWriting() {
        var composer = new NativeComposer<Map<String, Object>>();
        var emitter = Tree.newPropertyTree(composer).beginMap();

        assertThrows(NullPointerException.class, () -> emitter.nullEntry(null));
        assertThrows(NullPointerException.class, () -> emitter.entry(null, 1));
        assertThrows(NullPointerException.class, () -> emitter.beginMap(null));
        assertThrows(NullPointerException.class, () -> emitter.beginSequence(null));

        emitter.beginMap("user").entry("name", "Alice").endMap().endMap();
        assertEquals(Map.of("user", Map.of("name", "Alice")), composer.compose());
    }

    @Test
    void testNullPropertyValuesRejectedBeforeWriting() {
        var composer = new NativeComposer<Map<String, Object>>();
        var emitter = Tree.newPropertyTree(composer).beginMap();

        assertThrows(NullPointerException.class, () -> emitter.entry("text", (String) null));
        assertThrows(NullPointerException.class, () -> emitter.entry("count", (BigInteger) null));
        assertThrows(NullPointerException.class, () -> emitter.entry("price", (BigDecimal) null));

        emitter.entry("name", "Alice").endMap();
        assertEquals(Map.of("name", "Alice"), composer.compose());
    }

    @Test
    void testNullSequenceValuesRequireNullElement() {
        var composer = new NativeComposer<List<String>>();
        var emitter = Tree.newPropertyTree(composer).beginSequence();

        assertThrows(NullPointerException.class, () -> emitter.element((String) null));
        assertThrows(NullPointerException.class, () -> emitter.element((BigInteger) null));
        assertThrows(NullPointerException.class, () -> emitter.element((BigDecimal) null));

        emitter.nullElement().element("a").endSequence();
        assertEquals(Arrays.asList(null, "a"), composer.compose());
    }

    @Test
    void testInvalidNullOperationsLeaveContextIntact() {
        var composer = new NativeComposer<Map<String, Object>>();
        var emitter = Tree.newPropertyTree(composer).beginMap();

        assertThrows(NullPointerException.class, () -> emitter.nullEntry(null));
        assertThrows(IllegalStateException.class, emitter::nullElement);
        emitter.beginSequence("items");
        assertThrows(IllegalStateException.class, () -> emitter.nullEntry("key"));
        emitter.element("a").endSequence().endMap();

        assertEquals(Map.of("items", List.of("a")), composer.compose());
    }
}
