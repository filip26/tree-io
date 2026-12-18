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
package com.apicatalog.tree.io.java;

import java.lang.reflect.Array;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.Comparator;
import java.util.Deque;
import java.util.Iterator;
import java.util.Map;
import java.util.Map.Entry;
import java.util.NoSuchElementException;
import java.util.Objects;

import com.apicatalog.tree.io.Tree.Event;
import com.apicatalog.tree.io.Tree.Features;
import com.apicatalog.tree.io.Tree.NodeContext;
import com.apicatalog.tree.io.Tree.NodeType;
import com.apicatalog.tree.io.TreeProcessor;
import com.apicatalog.tree.io.TreeTraverser;

/**
 * Provides a stateful, non-recursive, depth-first iterator for arbitrary
 * tree-like structures. This class decouples the traversal algorithm from the
 * tree.
 */
public final class NativeTraverser implements TreeTraverser<Object>, TreeProcessor, Iterator<Event> {

    /** A sentinel value indicating that traversal depth is not limited. */
    public static final int UNLIMITED_DEPTH = -1;

    /**
     * A sentinel value indicating that the number of visited nodes is not limited.
     */
    public static final int UNLIMITED_NODES = -1;

    private final Deque<Object> stack;

    private Comparator<Entry<?, ?>> entryComparator;

    private int maxVisited;
    private int maxDepth;

    private int depth;
    private int visited;

    private Object currentNode;

    private NodeType currentNodeType;
    private NodeContext currentNodeContext;
    private int currentNodeDimension;

    /**
     * Creates a traverser for the specified node.
     *
     * @param node the root node to traverse
     */
    public NativeTraverser(Object node) {
        this(node, new ArrayDeque<>(), null);
    }

    /**
     * Creates a traverser for the specified node using the given map-entry
     * comparator.
     *
     * @param node            the root node to traverse
     * @param entryComparator the comparator used to order map entries, or
     *                        {@code null} to preserve the map's iteration order
     */
    public NativeTraverser(Object node, Comparator<Entry<?, ?>> entryComparator) {
        this(node, new ArrayDeque<>(), entryComparator);
    }

    /**
     * Creates a traverser with the specified traversal stack and entry comparator.
     *
     * @param node            the root node to traverse
     * @param stack           the stack used to maintain traversal state
     * @param entryComparator the comparator used to order map entries, or
     *                        {@code null}
     */
    private NativeTraverser(Object node, Deque<Object> stack, Comparator<Entry<?, ?>> entryComparator) {
        this.stack = stack;
        this.entryComparator = entryComparator;
        this.maxVisited = UNLIMITED_NODES;
        this.maxDepth = UNLIMITED_DEPTH;
        this.visited = 0;
        this.depth = 0;
        this.stack.push(node);
        this.currentNode = node;
        this.currentNodeContext = NodeContext.ROOT;
        this.currentNodeDimension = -1;
    }

    @Override
    public Features features() {
        return NativeComposer.FEATURES;
    }

    @Override
    public boolean hasNext() {
        return !stack.isEmpty();
    }

    @Override
    public Event next() {
        if (stack.isEmpty()) {
            throw new NoSuchElementException();
        }

        if (maxVisited > 0 && maxVisited < visited) {
            throw new IllegalStateException(
                    """
                    The maximum=%d visited nodes has been reached.
                    """.formatted(maxVisited));
        }
        if (maxDepth > 0 && maxDepth < depth) {
            throw new IllegalStateException(
                    """
                    The maximum traversal depth=%d has been reached.
                    """.formatted(maxDepth));
        }

        var item = stack.peek();

        var first = item instanceof NodeContext ctx
                && (NodeContext.FIRST_ENTRY_KEY == ctx || NodeContext.FIRST_ELEMENT == ctx);

        if (first) {
            stack.pop();
            item = stack.peek();
        }

        // reset structural dimension
        currentNodeDimension = -1;

        // map or collection iterator
        if (item instanceof Iterator<?> it) {

            if (!it.hasNext()) {
                stack.pop(); // remove iterator
                currentNode = stack.pop();

                switch (currentNode) {
                case Collection<?> col -> {
                    currentNodeType = NodeType.SEQUENCE;
                    currentNodeDimension = col.size();
                }
                case Map<?, ?> map -> {
                    currentNodeType = NodeType.MAP;
                    currentNodeDimension = map.size();
                }
                case Object[] array -> {
                    currentNodeType = NodeType.SEQUENCE;
                    currentNodeDimension = array.length;
                }
                default -> {
                    if (it instanceof PrimitiveArrayIternator primitiveArray) {
                        currentNodeType = NodeType.SEQUENCE;
                        currentNodeDimension = primitiveArray.length;

                    } else if (currentNode != null && currentNode.getClass().isArray() && currentNode.getClass().getComponentType().isPrimitive()) {
                        currentNodeType = NodeType.SEQUENCE;

                    } else {
                        throw new IllegalStateException();
                    }
                }
                }
                currentNodeContext = (NodeContext) stack.pop();
                depth -= 1;
                return (Event) stack.pop();
            }

            item = it.next();

            if (item instanceof Map.Entry<?, ?> entry) {
                // process map entry
                currentNodeContext = first ? NodeContext.FIRST_ENTRY_KEY : NodeContext.ENTRY_KEY;

                stack.push(entry);

                // process property key
                currentNode = entry.getKey();

            } else {
                // process collection element
                currentNodeContext = first ? NodeContext.FIRST_ELEMENT : NodeContext.ELEMENT;
                currentNode = item;
            }

        } else if (item instanceof Map.Entry<?, ?> entry) {
            // process property value
            currentNode = entry.getValue();
            // restore map iterator over entries
            stack.pop();
            currentNodeContext = NodeContext.ENTRY_VALUE;

        } else {
            currentNode = item;
            stack.pop();
        }

        visited++;

        return switch (currentNode) {
        case null -> {
            currentNodeType = NodeType.NULL;
            yield Event.SCALAR;
        }

        case Boolean bool -> {
            currentNodeType = bool ? NodeType.TRUE : NodeType.FALSE;
            yield Event.SCALAR;
        }

        case String string -> {
            currentNodeType = NodeType.STRING;
            yield Event.SCALAR;
        }

        case Number number -> {
            currentNodeType = NodeType.NUMBER;
            yield Event.SCALAR;
        }

        case Collection<?> col -> {
            stack.push(Event.END_SEQUENCE);
            stack.push(currentNodeContext);
            stack.push(col);
            stack.push(col.iterator());
            stack.push(NodeContext.FIRST_ELEMENT);

            depth += 1;
            currentNodeType = NodeType.SEQUENCE;
            currentNodeDimension = col.size();
            yield Event.BEGIN_SEQUENCE;
        }
        case Map<?, ?> map -> {
            stack.push(Event.END_MAP);
            stack.push(currentNodeContext);
            stack.push(map);

            if (entryComparator != null) {
                var sorted = new ArrayList<Entry<?, ?>>(map.entrySet());
                Collections.sort(sorted, entryComparator);
                stack.push(sorted.iterator());

            } else {
                stack.push(map.entrySet().iterator());
            }
            stack.push(NodeContext.FIRST_ENTRY_KEY);

            depth += 1;
            currentNodeType = NodeType.MAP;
            currentNodeDimension = map.size();
            yield Event.BEGIN_MAP;
        }

        case byte[] bytes -> {
            currentNodeType = NodeType.BINARY;
            yield Event.SCALAR;
        }

        // object arrays, i.e. String
        case Object[] array -> {
            stack.push(Event.END_SEQUENCE);
            stack.push(currentNodeContext);
            stack.push(array);
            stack.push(arrayIterator(array));
            stack.push(NodeContext.FIRST_ELEMENT);

            depth += 1;
            currentNodeType = NodeType.SEQUENCE;
            currentNodeDimension = array.length;
            yield Event.BEGIN_SEQUENCE;
        }

        // primitive array, i.e. int[], double[], etc.
        case Object primitives when primitives != null && primitives.getClass().isArray() && primitives.getClass().getComponentType().isPrimitive() -> {
            stack.push(Event.END_SEQUENCE);
            stack.push(currentNodeContext);
            stack.push(primitives);
            final var primitiveArrayIterator = new PrimitiveArrayIternator(primitives);
            stack.push(primitiveArrayIterator);
            stack.push(NodeContext.FIRST_ELEMENT);

            depth += 1;
            currentNodeType = NodeType.SEQUENCE;
            currentNodeDimension = primitiveArrayIterator.length;
            yield Event.BEGIN_SEQUENCE;
        }

        case Enum<?> enumeration -> {
            currentNode = enumeration.name();
            currentNodeType = NodeType.STRING;
            yield Event.SCALAR;
        }
        
        case Character ch -> {
            currentNode = Character.toString(ch);
            currentNodeType = NodeType.STRING;
            yield Event.SCALAR;
        }

        default -> throw new IllegalStateException(
                """
                Unexpected node value=%s"
                """.formatted(currentNode));
        };
    }

    /**
     * Resets the traverser to start a new traversal from the specified node.
     *
     * @param node the root node of the new traversal
     */
    public void reset(Object node) {
        this.stack.clear();
        this.stack.push(node);
        this.depth = 0;
        this.visited = 0;
        this.currentNode = node;
        this.currentNodeContext = NodeContext.ROOT;
        this.currentNodeDimension = -1;
    }

    /** Gets the total number of nodes visited so far. */
    public long visited() {
        return visited;
    }

    /**
     * Sets the maximum traversal depth. If the traversal reaches this depth, it
     * will not process the children of nodes at that depth.
     *
     * @param maxDepth the maximum depth, or {@link #UNLIMITED_DEPTH} for no limit.
     * @return this traverser
     */
    public NativeTraverser maxDepth(int maxDepth) {
        this.maxDepth = maxDepth;
        return this;
    }

    /**
     * Gets the configured maximum traversal depth.
     *
     * @return the maximum depth, or {@link #UNLIMITED_DEPTH} if no limit is set.
     */
    public int maxDepth() {
        return maxDepth;
    }

    /**
     * Sets the maximum number of nodes to visit. The traversal will throw an
     * {@link IllegalStateException} if this limit is exceeded.
     *
     * @param maxVisitedNodes the maximum number of nodes, or
     *                        {@link #UNLIMITED_NODES} for no limit.
     * @return this traverser
     */
    public NativeTraverser maxVisited(int maxVisitedNodes) {
        this.maxVisited = maxVisitedNodes;
        return this;
    }

    /**
     * Gets the configured maximum number of nodes to visit.
     *
     * @return the maximum node count, or {@link #UNLIMITED_NODES} if no limit is
     *         set.
     */
    public int maxVisited() {
        return maxVisited;
    }

    /**
     * Gets the node associated with the current traversal event.
     *
     * @return the current node
     */
    public Object node() {
        return currentNode;
    }

    @Override
    public NodeContext context() {
        return currentNodeContext;
    }

    @Override
    public Number numberValue() {
        return (Number) currentNode;
    }

    @Override
    public String stringValue() {
        return (String) currentNode;
    }

    @Override
    public byte[] binaryValue() {
        return (byte[]) currentNode;
    }

    @Override
    public NodeType nodeType() {
        return currentNodeType;
    }

    @Override
    public long dimension() {
        return currentNodeDimension;
    }

    /**
     * Sets the comparator used to order map entries during traversal.
     *
     * @param entryComparator the entry comparator, or {@code null} to use the map's
     *                        iteration order
     * @return this traverser
     */
    public NativeTraverser comparator(Comparator<Entry<?, ?>> entryComparator) {
        this.entryComparator = entryComparator;
        return this;
    }

    /**
     * Configures map entries to be traversed in lexical order of their keys, using
     * their string representations.
     *
     * @return this traverser
     */
    public NativeTraverser orderKeysLexically() {
        this.entryComparator = NativeTraverser::compareKeysLexically;
        return this;
    }

    /**
     * Compares two map entries by the string representations of their keys.
     *
     * @param a the first entry
     * @param b the second entry
     * @return a negative value, zero, or a positive value as the first key
     *         precedes, equals, or follows the second key lexically
     */
    public static int compareKeysLexically(Entry<?, ?> a, Entry<?, ?> b) {
        return Objects.toString(a.getKey()).compareTo(Objects.toString(b.getKey()));
    }

    private static class PrimitiveArrayIternator implements Iterator<Object> {

        final Object array;
        final int length;

        int index = 0;

        PrimitiveArrayIternator(Object array) {
            this.array = array;
            this.length = Array.getLength(array);
        }

        @Override
        public boolean hasNext() {
            return index < length;
        }

        @Override
        public Object next() {
            if (!hasNext()) {
                throw new NoSuchElementException();
            }
            return Array.get(array, index++);
        }
    }

    private static Iterator<Object> arrayIterator(Object[] array) {
        return new Iterator<Object>() {
            private int index = 0;

            @Override
            public boolean hasNext() {
                return index < array.length;
            }

            @Override
            public Object next() {
                if (!hasNext()) {
                    throw new NoSuchElementException();
                }
                return array[index++];
            }
        };
    }
}
