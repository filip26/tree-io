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
import java.math.BigDecimal;
import java.math.BigInteger;

import com.apicatalog.tree.io.Tree.Event;
import com.apicatalog.tree.io.Tree.NodeContext;

/**
 * Provides a uniform, performant, event-based abstraction for generating
 * tree-like data structures. This interface decouples the process of describing
 * a tree from its final representation, making it suitable for both
 * serialization and materialization.
 * <p>
 * This interface is explicitly designed to enable completely stateless,
 * stack-free generator implementations. To eliminate internal state tracking or
 * stacks within the generator, the responsibility of tracking the structural
 * hierarchy is shifted entirely to the caller. The {@link NodeContext} passed
 * into each method originates from the processing or traversal of a source tree
 * structure (e.g., a tree reader, walker, or visitor). This allows the
 * structural state to be piped directly from the source tracking mechanism into
 * the generator, enabling a zero-allocation, stateless data transformation or
 * rendering pipeline.
 * </p>
 * <p>
 * By leveraging this origin context per event, implementations can immediately
 * determine the correct structural layout, delimiters, or object-graph
 * placement deterministically without maintaining state records or looking up
 * an internal nesting stack.
 * </p>
 */
public interface TreeEmitter {

    /**
     * Accepts a tree event and delegates it to the corresponding emitter method.
     *
     * @param event  the event describing the operation to perform
     * @param cursor the cursor providing the current node's data and context
     * @return {@code true} when the event has been processed
     * @throws IllegalArgumentException if the event or node type is unsupported
     * @throws UncheckedIOException     if an I/O error occurs during serialization.
     */
    default boolean accept(Event event, TreeCursor cursor) {
        switch (event) {
        case BEGIN_MAP:
            beginMap(cursor.context(), cursor.dimension());
            return true;

        case END_MAP:
            endMap(cursor.context());
            return true;

        case BEGIN_SEQUENCE:
            beginSequence(cursor.context(), cursor.dimension());
            return true;

        case END_SEQUENCE:
            endSequence(cursor.context());
            return true;

        case SCALAR:
            switch (cursor.nodeType()) {
            case NULL -> nullValue(cursor.context());
            case TRUE -> booleanValue(cursor.context(), true);
            case FALSE -> booleanValue(cursor.context(), false);
            case STRING -> stringValue(cursor.context(), cursor.stringValue());
            case NUMBER -> numberValue(cursor.context(), cursor.numberValue());
            case BINARY -> binaryValue(cursor.context(), cursor.binaryValue());

            default -> throw new IllegalArgumentException(
                    """
                    Unexpected node type=%s"
                    """.formatted(cursor.nodeType()));
            }
            return true;

        case null:
            throw new IllegalArgumentException();
        }
    }

    // --- scalars ---

    /**
     * Adds a null value to the current context.
     *
     * @param context the structural context originating from the source tree
     *                traversal.
     * @throws UncheckedIOException  if an I/O error occurs during serialization.
     * @throws IllegalStateException
     */
    void nullValue(NodeContext context);

    /**
     * Adds a boolean value to the tree.
     *
     * @param context the structural context originating from the source tree
     *                traversal.
     * @param value   the boolean value to add.
     * @throws UncheckedIOException  if an I/O error occurs during serialization.
     * @throws IllegalStateException
     */
    void booleanValue(NodeContext context, boolean value);

    /**
     * Adds a string value to the tree.
     *
     * @param context the structural context originating from the source tree
     *                traversal.
     * @param value   the non-null string value to add.
     * @throws UncheckedIOException  if an I/O error occurs during serialization.
     * @throws IllegalStateException
     */
    void stringValue(NodeContext context, String value);

    /**
     * Adds a generic numeric value by routing it to the appropriate typed method.
     *
     * @param context the structural context originating from the source tree
     *                traversal.
     * @param value   the non-null numeric value to add.
     * @throws UncheckedIOException     if an I/O error occurs during serialization.
     * @throws IllegalArgumentException if the underlying numeric type is not
     *                                  supported.
     * @throws IllegalStateException
     */
    default void numberValue(NodeContext context, Number value) {
        switch (value) {
        case Byte b -> numericValue(context, b);
        case Short s -> numericValue(context, s);
        case Integer i -> numericValue(context, i);
        case Long l -> numericValue(context, l);
        case BigInteger bi -> numericValue(context, bi);

        case Float f -> numericValue(context, f);
        case Double d -> numericValue(context, d);
        case BigDecimal bd -> numericValue(context, bd);

        default -> throw new IllegalArgumentException(
                """
                Unsupported numeric type=%s, value=%s"
                """.formatted(value.getClass(), value));
        }
    }

    /**
     * Adds an integer value, 32-bit.
     *
     * @param context the structural context originating from the source tree
     *                traversal.
     * @param value   the int value to add.
     * @throws UncheckedIOException  if an I/O error occurs during serialization.
     * @throws IllegalStateException
     */
    default void numericValue(NodeContext context, int value) {
        numericValue(context, (long) value);
    }

    /**
     * Adds a long integer value, 64-bit.
     *
     * @param context the structural context originating from the source tree
     *                traversal.
     * @param value   the long value to add.
     * @throws UncheckedIOException  if an I/O error occurs during serialization.
     * @throws IllegalStateException
     */
    default void numericValue(NodeContext context, long value) {
        numericValue(context, BigInteger.valueOf(value));
    }

    /**
     * Adds an arbitrary-precision integer value.
     *
     * @param context the structural context originating from the source tree
     *                traversal.
     * @param value   the non-null BigInteger value to add.
     * @throws UncheckedIOException  if an I/O error occurs during serialization.
     * @throws IllegalStateException
     */
    void numericValue(NodeContext context, BigInteger value);

    /**
     * Adds single-precision, 32-bit, floating-point value to the specified context.
     *
     * @param context the structural context originating from the source tree
     *                traversal.
     * @param value   the float value to add.
     * @throws UncheckedIOException  if an I/O error occurs during serialization.
     * @throws IllegalStateException
     */
    default void numericValue(NodeContext context, float value) {
        numericValue(context, (double) value);
    }

    /**
     * Adds a double-precision, 64-bit, floating-point value to the specified
     * context.
     *
     * @param context the structural context originating from the source tree
     *                traversal.
     * @param value   the double value to add.
     * @throws UncheckedIOException  if an I/O error occurs during serialization.
     * @throws IllegalStateException
     */
    default void numericValue(NodeContext context, double value) {
        numericValue(context, BigDecimal.valueOf(value));
    }

    /**
     * Adds an arbitrary-precision decimal value to the specified context.
     *
     * @param context the structural context originating from the source tree
     *                traversal.
     * @param value   the non-null BigDecimal value to add.
     * @throws UncheckedIOException  if an I/O error occurs during serialization.
     * @throws IllegalStateException
     */
    void numericValue(NodeContext context, BigDecimal value);

    /**
     * Adds a binary data value to the specified context.
     *
     * @param context the structural context originating from the source tree
     *                traversal.
     * @param value   the non-null byte array to add.
     * @throws UncheckedIOException if an I/O error occurs during serialization.
     */
    void binaryValue(NodeContext context, byte[] value);

    // --- structures --

    /**
     * Begins a new map (or object) structure within the given context. Every call
     * to this method must be matched by a corresponding call to
     * {@link #endMap(NodeContext)}.
     *
     * @param context   the structural context originating from the source tree
     *                  traversal.
     * @param dimension an optional dimension, {@code -1} for undefined
     * @throws UncheckedIOException if an I/O error occurs during serialization.
     */
    void beginMap(NodeContext context, long dimension);

    /**
     * Ends the current map structure. This call must close the scope opened by the
     * corresponding {@link #beginMap(NodeContext, long)} call.
     *
     * @param context the structural context originating from the source tree
     *                traversal.
     * @throws UncheckedIOException if an I/O error occurs during serialization.
     */
    void endMap(NodeContext context);

    /**
     * Begins a new list, array, or sequence structure within the given context.
     * Every call to this method must be matched by a corresponding call to
     * {@link #endSequence(NodeContext)}.
     *
     * @param context   the structural context originating from the source tree
     *                  traversal.
     * @param dimension an optional dimension, {@code -1} for undefined
     * @throws UncheckedIOException  if an I/O error occurs during serialization.
     * @throws IllegalStateException
     */
    void beginSequence(NodeContext context, long dimension);

    /**
     * Ends the current sequence structure. This call must close the scope opened by
     * the corresponding {@link #beginSequence(NodeContext, long)} call.
     *
     * @param context the structural context originating from the source tree
     *                traversal.
     * @throws UncheckedIOException  if an I/O error occurs during serialization.
     * @throws IllegalStateException
     */
    void endSequence(NodeContext context);
}
