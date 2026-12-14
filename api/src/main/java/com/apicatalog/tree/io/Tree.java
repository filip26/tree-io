package com.apicatalog.tree.io;

import java.io.UncheckedIOException;
import java.math.BigDecimal;
import java.math.BigInteger;
import java.util.Arrays;
import java.util.Collection;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.stream.Collectors;
import java.util.stream.Stream;

import com.apicatalog.tree.io.java.NativeComposer;
import com.apicatalog.tree.io.java.NativeTraverser;
import com.apicatalog.tree.io.util.PropertyTreeEmitter;

public final class Tree {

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
    public static boolean identical(TreeTraverser<?> tree1, TreeTraverser<?> tree2, ScalarEquality scalarEquals) {

        while (tree1.hasNext() && tree2.hasNext()) {

            var event1 = tree1.next();
            var event2 = tree2.next();

            if (!Objects.equals(event1, event2)
                    // cursor
                    || !Objects.equals(tree1.nodeType(), tree2.nodeType())
                    || (tree1.nodeType().isScalar() && !scalarEquals.test(tree1, tree2))) {

                return false;
            }
        }

        return !tree1.hasNext() && !tree2.hasNext();
    }

    public static boolean deepEquals(Object a, Object b) {

        if (a == b) {
            return true;
        }

        if (a == null || b == null) {
            return false;
        }

        if (a instanceof Map<?, ?> mapA && b instanceof Map<?, ?> mapB) {
            if (mapA.size() != mapB.size()) {
                return false;
            }
            if (mapA.isEmpty()) {
                return true;
            }
            for (var entry : mapA.entrySet()) {
                if (!mapB.containsKey(entry.getKey())
                        || !deepEquals(entry.getValue(), mapB.get(entry.getKey()))) {
                    return false;
                }
            }
            return true;

        } else if (a instanceof Collection<?> colA && b instanceof Collection<?> colB) {
            if (colA.size() != colB.size()) {
                return false;
            }
            if (colA.isEmpty()) {
                return true;
            }

            var it1 = colA.iterator();
            var it2 = colB.iterator();

            while (it1.hasNext() && it2.hasNext()) {
                if (!deepEquals(it1.next(), it2.next())) {
                    return false;
                }
            }
            return !it1.hasNext() && !it2.hasNext();

        } else if (a instanceof String sa && b instanceof String sb) {
            return sa.equals(sb);

        } else if (a instanceof Number na && b instanceof Number nb) {
            return asDecimal(na).equals(asDecimal(nb));

        } else if (a instanceof Boolean ba && b instanceof Boolean bb) {
            return Objects.equals(ba, bb);

        } else if (a instanceof byte[] aa && b instanceof byte[] ab) {
            return Arrays.equals(aa, ab);

        } else if (a instanceof Object[] aa && b instanceof Object[] ab) {

            if (aa.length != ab.length) {
                return false;
            }
            if (aa.length == 0) {
                return true;
            }
            for (int i = 0; i < aa.length; i++) {
                if (!deepEquals(aa[i], ab[i])) {
                    return false;
                }
            }
            return true;
        }

        return false;
    }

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
     * Converts a given node to a {@link BigDecimal}, if possible. This method can
     * be used to treat both numeric and string nodes as decimal values.
     *
     * @param node the node to convert.
     * @return the {@link BigDecimal} representation.
     * @throws NumberFormatException if a string node cannot be parsed into a
     *                               BigDecimal.
     * @throws ClassCastException    if the node is neither a number nor a string.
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

    public static Collection<?> asCollection(Object node) {
        return node instanceof Collection col
                ? col
                : node != null
                        ? List.of(node)
                        : List.of();
    }

    public static boolean isIntegral(Object node) {
        return node != null
                && (node instanceof Integer
                        || node instanceof Long
                        || node instanceof BigInteger);
    }

    public static boolean isNode(Object node) {
        return isScalar(node)
                || node instanceof Map
                || node instanceof Collection
                || node.getClass().isArray();
    }

    public static boolean isScalar(Object node) {
        return node == null
                || node instanceof String
                || node instanceof Boolean
                || node instanceof Integer
                || node instanceof Long
                || node instanceof BigInteger
                || node instanceof Double
                || node instanceof BigDecimal
                || node instanceof Float
                || node instanceof byte[];
    }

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

    public enum Event {
        BEGIN_MAP,
        END_MAP,
        BEGIN_SEQUENCE,
        END_SEQUENCE,
        SCALAR,
    }

    // --- ... ---

    @FunctionalInterface
    public interface EventConsumer {
        /**
         * 
         * @param <T>
         * @param event
         * @param cursor
         * @return
         * @throws UncheckedIOException if an I/O error occurs during serialization.
         */
        <T extends TreeCursor> boolean accept(Event event, T cursor);
    }

    @FunctionalInterface
    public interface ScalarEquality {
        boolean test(TreeCursor cursor1, TreeCursor cursor2);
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
