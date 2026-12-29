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

import java.math.BigDecimal;
import java.math.BigInteger;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Deque;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

import com.apicatalog.tree.io.Tree.Features;
import com.apicatalog.tree.io.Tree.NodeContext;
import com.apicatalog.tree.io.Tree.NodeType;
import com.apicatalog.tree.io.TreeComposer;
import com.apicatalog.tree.io.TreeProcessor;

/**
 * Composes tree events into native Java objects.
 * <p>
 * Maps are represented by {@link Map}, sequences by {@link List}, and scalar
 * values by their corresponding Java types. Binary values are represented by
 * {@code byte[]} arrays.
 * </p>
 * <p>
 * The composer maintains an internal stack to construct nested structures and
 * associate map keys with their corresponding values.
 * </p>
 *
 * @param <T> the type of the composed tree
 */
public final class NativeComposer<T> implements TreeComposer<T>, TreeProcessor {

    private final Deque<Object> stack;

    static final Features FEATURES = new Features(
            // keys
            Set.of(
                    NodeType.SEQUENCE,
                    NodeType.MAP,
                    NodeType.NUMBER,
                    NodeType.STRING),
            // nodes
            Set.of(
                    NodeType.SEQUENCE,
                    NodeType.MAP,
                    NodeType.NUMBER,
                    NodeType.STRING,
                    NodeType.BINARY,
                    NodeType.FALSE,
                    NodeType.TRUE,
                    NodeType.NULL));

    /**
     * Creates a composer for building native Java tree representations.
     */
    public NativeComposer() {
        this.stack = new ArrayDeque<>();
    }

    @Override
    public Features features() {
        return FEATURES;
    }

    /**
     * Returns the composed tree.
     *
     * @return the composed tree
     * @throws IllegalStateException if the composition contains unfinished
     *                               structures
     */
    @SuppressWarnings("unchecked")
    @Override
    public T compose() {
        if (stack.size() > 1) {
            throw new IllegalStateException();
        }
        if (stack.isEmpty()) {
            return null;
        }
        return (T) stack.peek();
    }

    @SuppressWarnings("unchecked")
    public void nullValue(NodeContext context) {
        // root
        if (stack.isEmpty()) {
            return;
        }
        switch (context) {
        case FIRST_ELEMENT, ELEMENT:
            ((Collection<?>) stack.peek()).add(null);
            return;

        case ENTRY_VALUE:
            var key = stack.pop();
            ((Map<Object, ?>) stack.peek()).put(key, null);
            return;

        case ROOT:
            return;

        case FIRST_ENTRY_KEY, ENTRY_KEY:
            throw new IllegalStateException();
        }
    }

    @Override
    public void booleanValue(NodeContext context, boolean value) {
        stack.push(value);
        next(context);
    }

    @Override
    public void stringValue(NodeContext context, String value) {
        stack.push(value);
        next(context);
    }

    @Override
    public void numberValue(NodeContext context, Number value) {
        stack.push(value);
        next(context);
    }

    @Override
    public void numericValue(NodeContext context, int value) {
        stack.push(value);
        next(context);
    }

    @Override
    public void numericValue(NodeContext context, long value) {
        stack.push(value);
        next(context);
    }

    @Override
    public void numericValue(NodeContext context, BigInteger value) {
        stack.push(value);
        next(context);
    }

    @Override
    public void numericValue(NodeContext context, float value) {
        stack.push(value);
        next(context);
    }

    @Override
    public void numericValue(NodeContext context, double value) {
        stack.push(value);
        next(context);
    }

    @Override
    public void numericValue(NodeContext context, BigDecimal value) {
        stack.push(value);
        next(context);
    }

    @Override
    public void binaryValue(NodeContext context, byte[] value) {
        stack.push(value);
        next(context);
    }

    @Override
    public void beginMap(NodeContext context, long dimension) {
        stack.push(
                dimension > 0 && dimension <= Integer.MAX_VALUE
                        ? LinkedHashMap.<Object, Object>newLinkedHashMap((int) dimension)
                        : new LinkedHashMap<>());
    }

    @Override
    public void endMap(NodeContext context) {
        if (stack.peek() instanceof Map) {
            next(context);
            return;
        }
        throw new IllegalStateException("Unexpected map end event, procesing=" + stack.peek());
    }

    @Override
    public void beginSequence(NodeContext context, long dimension) {
        stack.push(dimension > 0 && dimension <= Integer.MAX_VALUE ? new ArrayList<>((int) dimension) : new ArrayList<>());
    }

    @Override
    public void endSequence(NodeContext context) {
        if (stack.peek() instanceof Collection) {
            next(context);
            return;
        }
        throw new IllegalStateException("Unexpected sequence end event, procesing=" + stack.peek());
    }

    @SuppressWarnings("unchecked")
    private void next(NodeContext context) {
        switch (context) {
        case FIRST_ELEMENT, ELEMENT:
            var element = stack.pop();
            ((Collection<Object>) stack.peek()).add(element);
            return;

        case ENTRY_VALUE:
            var value = stack.pop();
            var key = stack.pop();
            ((Map<Object, Object>) stack.peek()).put(key, value);
            return;

        case FIRST_ENTRY_KEY, ENTRY_KEY:
            return;

        case ROOT:
            return;
        }
    }
}
