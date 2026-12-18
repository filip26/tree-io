/*
 * Copyright 2025-2026 the original author or authors.
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 * http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */
package com.apicatalog.tree.io;

import java.io.UncheckedIOException;
import java.lang.reflect.Array;
import java.math.BigDecimal;
import java.math.BigInteger;
import java.util.Arrays;
import java.util.Collection;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.function.BiPredicate;
import java.util.stream.Collectors;
import java.util.stream.Stream;

import com.apicatalog.tree.io.java.NativeComposer;
import com.apicatalog.tree.io.java.NativeTraverser;
import com.apicatalog.tree.io.util.PropertyTreeEmitter;

/**
 * Provides utility methods for reading, writing, copying, comparing, and
 * converting tree structures.
 *
 * <p>
 * A tree is composed of scalar values and structural nodes, such as maps,
 * collections, and arrays. The methods provide a common interface for working
 * with these structures independently.
 *
 * <p>
 * Tree traversal and structural comparison use iterative processing to support
 * deeply nested structures without relying on recursive method calls.
 * 
 * @since 1.0.0
 */
public final class Tree {

    private Tree() {
        // protected
    }

    /**
     * Parses input from the given parser into a tree structure composed of Map,
     * List, String, Number, and other supported types.
     *
     * @param <T>    the type of the resulting tree structure
     * @param parser the source parser used to read input
     * @return the parsed tree structure
     * @throws UncheckedIOException if an I/O error occurs during parsing
     */
    public static <T> T read(TreeParser parser) throws UncheckedIOException {
        return (T) read(parser, new NativeComposer<T>());
    }

    /**
     * Parses input from the given parser into a tree structure constructed by the
     * provided composer.
     *
     * @param <T>      the type of the resulting tree structure
     * @param parser   the source parser used to read input
     * @param composer the target composer used to assemble the tree
     * @return the composed tree structure
     * @throws UncheckedIOException if an I/O error occurs during parsing
     */
    public static <T> T read(TreeParser parser, TreeComposer<T> composer) throws UncheckedIOException {
        parser.parse(composer::accept);
        return composer.compose();
    }

    /**
     * Serializes the provided tree node to the given emitter using a native
     * traverser.
     *
     * @param <T>     the type of the tree node
     * @param node    the tree structure to serialize
     * @param emitter the target emitter
     * @throws UncheckedIOException if an I/O error occurs during emission
     */
    public static <T> void write(T node, TreeEmitter emitter) throws UncheckedIOException {
        if (node == null) {
            emitter.nullValue(NodeContext.ROOT);
            return;
        }
        write(new NativeTraverser(node), emitter);
    }

    /**
     * Streams events from the traverser to the given emitter.
     *
     * @param traverser the source traverser
     * @param emitter   the target emitter
     * @throws UncheckedIOException if an I/O error occurs during the process
     */
    public static void write(TreeTraverser<?> traverser, TreeEmitter emitter) throws UncheckedIOException {
        traverser.traverse(emitter::accept);
    }

    /**
     * Performs a direct structural copy from the parser to the emitter.
     *
     * @param parser  the source parser
     * @param emitter the target emitter
     * @throws UncheckedIOException if an I/O error occurs during the copy
     */
    public static void copy(TreeParser parser, TreeEmitter emitter) throws UncheckedIOException {
        parser.parse(emitter::accept);
    }

    /**
     * Creates a structural clone of the traversed tree into the new format provided
     * by the composer.
     *
     * @param <T>       the type of the resulting cloned tree
     * @param traverser the source traverser
     * @param composer  the target composer to build the clone
     * @return the cloned tree structure
     */
    public static <T> T clone(TreeTraverser<?> traverser, TreeComposer<T> composer) {
        traverser.traverse(composer::accept);
        return composer.compose();
    }

    /**
     * Determines structural and content-wise equality between two trees using
     * pull-based, non-recursive, iteration.
     *
     * @param tree1        the first tree to compare
     * @param tree2        the second tree to compare
     * @param scalarEquals the strategy to compare scalar values
     * @return true if both trees are identical in structure and content
     */
    public static boolean identical(TreeTraverser<?> tree1, TreeTraverser<?> tree2, BiPredicate<TreeCursor, TreeCursor> scalarEquals) {

        while (tree1.hasNext() && tree2.hasNext()) {

            var event1 = tree1.next();
            var event2 = tree2.next();

            if (!Objects.equals(event1, event2)
                    // cursor
                    || tree1.nodeType() != tree2.nodeType()
                    || (tree1.nodeType().isScalar() && !scalarEquals.test(tree1, tree2))) {

                return false;
            }
        }

        return !tree1.hasNext() && !tree2.hasNext();
    }

    /**
     * Determines deep equality between two values using standard numeric equality.
     *
     * <p>
     * Supports scalar values, primitive arrays, object arrays, collections, maps,
     * and nested structures. Nested structures are compared using pull-based,
     * non-recursive iteration.
     *
     * <p>
     * Numeric values are compared using {@link Objects#equals(Object, Object)}.
     *
     * @param a the first value to compare
     * @param b the second value to compare
     * @return {@code true} if both values are deeply equal
     */
    public static boolean deepEquals(Object a, Object b) {
        return deepEquals(a, b, -1, Objects::equals);
    }

    /**
     * Determines deep equality between two values using standard numeric equality.
     *
     * <p>
     * Supports scalar values, primitive arrays, object arrays, collections, maps,
     * and nested structures. Nested structures are compared using pull-based,
     * non-recursive iteration.
     *
     * <p>
     * Numeric values are compared using {@link Objects#equals(Object, Object)}.
     *
     * @param a     the first value to compare
     * @param b     the second value to compare
     * @param limit the maximum number of nodes to visit or {@code -1}, will throw
     *              an {@link IllegalStateException} if this limit is exceeded
     * @return {@code true} if both values are deeply equal
     */
    public static boolean deepEquals(Object a, Object b, int limit) {
        return deepEquals(a, b, limit, Objects::equals);
    }

    /**
     * Determines deep equality between two values using the specified numeric
     * equality strategy.
     *
     * <p>
     * Supports scalar values, primitive arrays, object arrays, collections, maps,
     * and nested structures. Nested structures are compared using pull-based,
     * non-recursive iteration.
     *
     * <p>
     * Numeric values, including elements of numeric primitive arrays, are compared
     * using the supplied {@code numberEquals} predicate. Other scalar values use
     * their standard equality semantics.
     *
     * @param a            the first value to compare
     * @param b            the second value to compare
     * @param limit        the maximum number of nodes to visit or {@code -1}, will
     *                     throw an {@link IllegalStateException} if this limit is
     *                     exceeded
     * @param numberEquals the strategy to compare numeric values
     * @return {@code true} if both values are deeply equal
     * @throws NullPointerException if {@code numberEquals} is {@code null}
     */
    public static boolean deepEquals(Object a, Object b, int limit, BiPredicate<Number, Number> numberEquals) {

        if (a == b) {
            return true;
        }

        if (a == null || b == null) {
            return false;
        }

        // strings
        if (a instanceof String && b instanceof String || a instanceof Boolean && b instanceof Boolean) {
            return Objects.equals(a, b);
        }

        // numbers
        if (a instanceof Number na && b instanceof Number nb) {
            return numberEquals.test(na, nb);
        }

        // traverse maps and collections
        if (a instanceof Collection && b instanceof Collection
                || a instanceof Map && b instanceof Map
                || a instanceof Object[] && b instanceof Object[]) {
            return identical(
                    new NativeTraverser(a).maxVisited(limit).orderKeysLexically(),
                    new NativeTraverser(b).maxVisited(limit).orderKeysLexically(),
                    (aa, bb) -> {

                        if (aa.nodeType() != bb.nodeType()) {
                            return false;
                        }
                        return switch (aa.nodeType()) {
                        case NULL, TRUE, FALSE -> true;
                        case BINARY -> Arrays.equals(aa.binaryValue(), bb.binaryValue());
                        case STRING -> Objects.equals(aa.stringValue(), bb.stringValue());
                        case NUMBER -> numberEquals.test(aa.numberValue(), bb.numberValue());
                        case MAP, SEQUENCE -> throw new IllegalStateException();
                        default -> false;
                        };
                    });
        }

        // binary arrays
        if (a instanceof byte[] ba && b instanceof byte[] bb) {
            return Arrays.equals(ba, bb);
        }

        // custom enums
        if (a instanceof Enum ea && b instanceof Enum eb) {
            return ea == eb;
        }

        // other primitive arrays
        if (a.getClass().isArray() && a.getClass().getComponentType().isPrimitive()
                && b.getClass().isArray() && b.getClass().getComponentType().isPrimitive()) {

            int length = Array.getLength(a);

            if (length != Array.getLength(b)) {
                return false;
            }

            for (int i = 0; i < length; i++) {
                var aa = Array.get(a, i);
                var bb = Array.get(b, i);

                if (aa instanceof Number na && bb instanceof Number nb) {
                    if (!numberEquals.test(na, nb)) {
                        return false;
                    }
                } else if (!Objects.equals(aa, bb)) {
                    return false;
                }
            }
            return true;
        }
        return false;
    }

    /**
     * Creates a property-tree ({@code Map<String, ?>}) emitter that delegates to
     * the supplied emitter.
     *
     * @param emitter the underlying tree emitter
     * @return a property-tree emitter
     */
    public static PropertyTreeEmitter newPropertyTree(TreeEmitter emitter) {
        return new PropertyTreeEmitter(emitter);
    }

    // --- Convenience & Type Coercion Methods ---

    /**
     * Returns the node's contents as a universal {@link Iterable}. This is a
     * convenience method that enables uniform iteration logic.
     * <ul>
     * <li>If the node is a collection, returns its elements.</li>
     * <li>If the node is not a collection, wraps it in a single-element
     * iterable.</li>
     * <li>If the node is {@code null}, returns an empty iterable.</li>
     * <li>If the node is a stream, consumes it and collects its elements.</li>
     * </ul>
     *
     * @param node the node to convert.
     * @return a non-null {@link Iterable} representing the node's contents.
     */
    @SuppressWarnings({ "rawtypes", "unchecked" })
    public static Iterable<? extends Object> asIterable(Object node) {
        if (node == null) {
            return List.of();
        }
        if (node instanceof Collection) {
            return (Collection) node;
        }
        if (node instanceof Stream) {
            return ((Stream<Object>) node).collect(Collectors.toList());
        }
        return List.of(node);
    }

    /**
     * Returns the node's contents as a universal {@link Stream}.
     *
     * <p>
     * If the node is already a stream, it is returned directly. Collections are
     * converted to streams, scalar values are wrapped in a single-element stream,
     * and {@code null} produces an empty stream.
     *
     * @param node the node to convert.
     * @return a non-null {@link Stream} representing the node's contents.
     */
    public static Stream<? extends Object> asStream(Object node) {
        if (node == null) {
            return Stream.empty();
        }
        if (node instanceof Stream<?> stream) {
            return stream;
        }
        if (node instanceof Collection<?> collection) {
            return collection.stream();
        }
        return Stream.of(node);
    }

    /**
     * Returns a string representation of the node, coercing non-string scalar types
     * where applicable.
     *
     * @param node the node to convert.
     * @return a string representation of the node's value.
     */
    public static String asString(Object node) {
        if (node instanceof String stringValue) {
            return stringValue;
        }
        return Objects.toString(node);
    }

    /**
     * Converts a given node to a {@link BigDecimal}, if possible.
     *
     * @param node the node to convert.
     * @return the {@link BigDecimal} representation.
     * @throws NumberFormatException    if a string node cannot be parsed into a
     *                                  BigDecimal.
     * @throws IllegalArgumentException if the node is neither a number nor a
     *                                  string.
     */
    public static BigDecimal asDecimal(Object node) {
        return switch (node) {
        case BigDecimal bd -> bd;
        case BigInteger bi -> new BigDecimal(bi);
        case Float f -> BigDecimal.valueOf(f.doubleValue());
        case Double d -> BigDecimal.valueOf(d);
        case Long l -> BigDecimal.valueOf(l);
        case Integer i -> BigDecimal.valueOf(i);
        case Short s -> BigDecimal.valueOf(s);
        case Byte b -> BigDecimal.valueOf(b);
        case Number n -> new BigDecimal(n.toString());
        default -> throw new IllegalArgumentException();
        };
    }

    /**
     * Returns the node as a collection.
     *
     * <p>
     * If the node is already a collection, it is returned directly. Otherwise, a
     * non-null node is wrapped in a single-element collection. A null node produces
     * an empty collection.
     *
     * @param node the node to convert
     * @return the collection representing the node's contents
     */
    public static Collection<?> asCollection(Object node) {
        return node instanceof Collection col
                ? col
                : node != null
                        ? List.of(node)
                        : List.of();
    }

    /**
     * Determines whether the node represents an integral numeric value.
     *
     * <p>
     * Recognizes {@link Byte}, {@link Short}, {@link Integer}, {@link Long}, and
     * {@link BigInteger}. Floating-point and decimal types are not considered
     * integral, even when their values have no fractional part.
     *
     * @param node the node to inspect
     * @return {@code true} if the node is an integral numeric type
     */
    public static boolean isIntegral(Object node) {
        return node != null
                && (node instanceof Byte
                        || node instanceof Short
                        || node instanceof Integer
                        || node instanceof Long
                        || node instanceof BigInteger);
    }

    /**
     * Determines whether the supplied object represents a supported tree node.
     *
     * <p>
     * Supported nodes include scalar values, maps, collections, and arrays.
     *
     * @param node the object to inspect
     * @return {@code true} if the object represents a supported tree node
     */
    public static boolean isNode(Object node) {
        return isScalar(node)
                || node instanceof Map<?, ?>
                || node instanceof Collection<?>
                || node.getClass().isArray();
    }

    /**
     * Determines whether the supplied object represents a scalar tree node.
     *
     * <p>
     * Scalar nodes include {@code null}, strings, booleans, numbers, and binary
     * byte arrays.
     *
     * @param node the object to inspect
     * @return {@code true} if the object represents a scalar node
     */
    public static boolean isScalar(Object node) {
        return node == null
                || node instanceof String
                || node instanceof Boolean
                || node instanceof Number
                || node instanceof byte[];
    }

    /**
     * Determines the {@link NodeType} corresponding to the supplied object.
     *
     * @param node the object to inspect
     * @return the corresponding node type
     * @throws IllegalArgumentException if the object is not a recognized node type
     */
    public static NodeType type(Object node) {
        if (node == null) {
            return NodeType.NULL;
        }
        if (node instanceof String) {
            return NodeType.STRING;
        }
        if (node instanceof Boolean) {
            return ((boolean) node) ? NodeType.TRUE : NodeType.FALSE;
        }
        if (node instanceof Number) {
            return NodeType.NUMBER;
        }
        if (node instanceof Map) {
            return NodeType.MAP;
        }
        if (node instanceof Collection) {
            return NodeType.SEQUENCE;
        }
        if (node instanceof byte[]) {
            return NodeType.BINARY;
        }
        if (node.getClass().isArray()) {
            return NodeType.SEQUENCE;
        }

        throw new IllegalArgumentException("Unrecognized node type='" + node.getClass() + ", value=" + node + "'.");
    }

    /**
     * Represents structural events generated during tree traversal.
     */
    public enum Event {
        BEGIN_MAP,
        END_MAP,
        BEGIN_SEQUENCE,
        END_SEQUENCE,
        SCALAR,
    }

    /**
     * Consumes structural events produced during tree traversal.
     */
    @FunctionalInterface
    public interface EventConsumer {

        /**
         * Accepts a structural event and its associated cursor.
         *
         * @param <T>    the type of the tree cursor
         * @param event  the event being consumed
         * @param cursor the cursor providing access to the current node
         * @return {@code true} if the event was accepted; {@code false} otherwise
         * @throws UncheckedIOException if an I/O error occurs during serialization
         */
        <T extends TreeCursor> boolean accept(Event event, T cursor);
    }

    /**
     * Defines the structural role of the token or value being emitted. Ordinarily
     * originates from the structural state of the source tree during traversal,
     * allowing a stack-free generator to map the incoming node accurately.
     */
    public enum NodeContext {
        /**
         * Indicates the node is the top-level root of the tree structure.
         */
        ROOT,

        /**
         * Indicates the node is the very first element within an ordered sequence or
         * array.
         */
        FIRST_ELEMENT,

        /**
         * Indicates the node is an element within an ordered sequence or array.
         */
        ELEMENT,

        /**
         * Indicates the node functions as the very first key within a map or object
         * structure.
         */
        FIRST_ENTRY_KEY,

        /**
         * Indicates the node functions as a key within a map or object structure.
         */
        ENTRY_KEY,

        /**
         * Indicates the node functions as a value associated with a key within a map or
         * object structure.
         */
        ENTRY_VALUE,
    }

    /**
     * Represents the supported types of tree nodes.
     */
    public enum NodeType {

        /**
         * Mapping structure of key-value pairs, such as a JSON object or
         * dictionary-like node. Each key is typically a string associated with a nested
         * node.
         */
        MAP(false),

        /**
         * Ordered sequence of elements, such as a JSON array or list. Elements may be
         * scalar or structural nodes.
         */
        SEQUENCE(false),

        /**
         * Textual scalar value. Represents a string node within the tree.
         */
        STRING(true),

        /**
         * Numeric scalar value. Represents an integer or decimal number node.
         */
        NUMBER(true),

        /**
         * Binary scalar value, typically a byte sequence or encoded binary content.
         */
        BINARY(true),

        /**
         * Boolean literal {@code true}.
         */
        TRUE(true),

        /**
         * Boolean literal {@code false}.
         */
        FALSE(true),

        /**
         * Null literal value.
         */
        NULL(true);

        private final boolean scalar;

        NodeType(boolean scalar) {
            this.scalar = scalar;
        }

        /**
         * Returns whether this node type represents a scalar value.
         *
         * @return {@code true} if the node is scalar; {@code false} otherwise
         */
        public boolean isScalar() {
            return scalar;
        }

        /**
         * Returns whether this node type represents a structural container.
         *
         * @return {@code true} if the node is structural (non-scalar)
         */
        public boolean isStructure() {
            return !scalar;
        }
    }

    /**
     * Describes the node types supported by a tree adapter.
     *
     * <p>
     * The supported key types and node types are stored as immutable sets.
     *
     * @param keys  the scalar types supported as map keys
     * @param nodes the complete set of supported node types
     */
    public static final record Features(
            Set<NodeType> keys,
            Set<NodeType> nodes) {

        public Features {
            keys = keys == null ? Set.of() : Set.copyOf(keys);
            nodes = nodes == null ? Set.of() : Set.copyOf(nodes);
        }

        /**
         * Returns the set of scalar types that are supported as keys in map nodes. For
         * example, a JSON-based adapter would return only {@link NodeType#STRING},
         * whereas a CBOR-based adapter might return multiple scalar types.
         *
         * @return an immutable set of supported key {@link NodeType}s.
         */
        @Override
        public Set<NodeType> keys() {
            return keys;
        }

        /**
         * Returns the complete set of node types that this adapter is capable of
         * representing.
         *
         * @return an immutable set of supported {@link NodeType}s.
         */
        @Override
        public Set<NodeType> nodes() {
            return nodes;
        }
    }
}
