package com.apicatalog.tree.io.util;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.Arrays;
import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.Test;

import com.apicatalog.tree.io.Tree;
import com.apicatalog.tree.io.java.NativeComposer;

class PropertyTreeEmitterTest {

    @Test
    void testExplicitNullAndOmittedProperty() {
        var composer = new NativeComposer<Map<String, Object>>();

        Tree.newPropertyTree(composer).beginMap()
                .nullEntry("email")
                .entry("phone", (String) null)
                .entry("name", "Alice")
                .nullEntry("address")
                .endMap();

        var result = composer.compose();
        assertTrue(result.containsKey("email"));
        assertNull(result.get("email"));
        assertFalse(result.containsKey("phone"));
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
    void testInvalidNullOperationsLeaveContextIntact() {
        var composer = new NativeComposer<Map<String, Object>>();
        var emitter = Tree.newPropertyTree(composer).beginMap();

        assertThrows(IllegalArgumentException.class, () -> emitter.nullEntry(null));
        assertThrows(IllegalStateException.class, emitter::nullElement);
        emitter.beginSequence("items");
        assertThrows(IllegalStateException.class, () -> emitter.nullEntry("key"));
        emitter.element("a").endSequence().endMap();

        assertEquals(Map.of("items", List.of("a")), composer.compose());
    }
}
