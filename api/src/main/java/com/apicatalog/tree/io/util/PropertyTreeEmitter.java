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
package com.apicatalog.tree.io.util;

import java.math.BigDecimal;
import java.math.BigInteger;
import java.util.ArrayDeque;
import java.util.Deque;
import java.util.Objects;
import java.util.function.Function;
import java.util.function.Supplier;

import com.apicatalog.tree.io.Tree.NodeContext;
import com.apicatalog.tree.io.TreeEmitter;

/**
 * Emits a property tree, represented by a map with string keys, through a
 * {@link TreeEmitter}.
 * <p>
 * Use {@link #nullEntry(String)} and {@link #nullElement()} for explicit nulls.
 * The two-argument entry methods and the element methods reject null values.
 * </p>
 */
public final class PropertyTreeEmitter {

    private final TreeEmitter emitter;
    private final Deque<NodeContext> contexts;

    /**
     * Creates a property tree emitter backed by the specified tree emitter.
     *
     * @param emitter the emitter that receives the tree events
     */
    public PropertyTreeEmitter(TreeEmitter emitter) {
        this.emitter = emitter;
        this.contexts = new ArrayDeque<>();
        this.contexts.push(NodeContext.ROOT);
    }

    /**
     * Begins a map with an unspecified dimension.
     *
     * @return this property tree emitter
     */
    public PropertyTreeEmitter beginMap() {
        return beginMap(-1);
    }

    /**
     * Begins a map with the specified dimension.
     *
     * @param dimension the number of map entries, or {@code -1} if unknown
     * @return this property tree emitter
     */
    public PropertyTreeEmitter beginMap(int dimension) {
        emitter.beginMap(contexts.peek(), dimension);
        contexts.push(NodeContext.FIRST_ENTRY_KEY);
        return this;
    }

    /**
     * Begins a nested map as the value associated with the specified key.
     *
     * @param key the property key
     * @return this property tree emitter
     * @throws IllegalStateException if the current context does not accept a map
     *                               key
     * @throws NullPointerException  if the key is {@code null}
     */
    public PropertyTreeEmitter beginMap(String key) {
        return beginMap(key, -1);
    }

    /**
     * Begins a nested map as the value associated with the specified key.
     *
     * @param key       the property key
     * @param dimension the number of map entries, or {@code -1} if unknown
     * @return this property tree emitter
     * @throws IllegalStateException if the current context does not accept a map
     *                               key
     * @throws NullPointerException  if the key is {@code null}
     */
    public PropertyTreeEmitter beginMap(String key, int dimension) {
        if (NodeContext.ENTRY_KEY != contexts.peek() && NodeContext.FIRST_ENTRY_KEY != contexts.peek()) {
            throw new IllegalStateException();
        }
        emitKey(key);
        contexts.push(NodeContext.ENTRY_VALUE);
        beginMap(dimension);
        return this;
    }

    /**
     * Ends the current map.
     *
     * @return this property tree emitter
     * @throws IllegalStateException if the current context is not inside a map
     */
    public PropertyTreeEmitter endMap() {
        if (NodeContext.ENTRY_KEY != contexts.peek() && NodeContext.FIRST_ENTRY_KEY != contexts.peek()) {
            throw new IllegalStateException();
        }
        contexts.pop();
        emitter.endMap(contexts.peek());
        if (NodeContext.ENTRY_VALUE == contexts.peek()) {
            contexts.pop();
            contexts.push(NodeContext.ENTRY_KEY);
        } else if (NodeContext.FIRST_ELEMENT == contexts.peek()) {
            contexts.pop();
            contexts.push(NodeContext.ELEMENT);
        }
        return this;
    }

    /**
     * Emits a string-valued property. The property value must not be {@code null}.
     * Use {@link #nullEntry(String)} to emit an explicit null.
     *
     * @param key   the property key
     * @param value the property value
     * @return this property tree emitter
     * @throws NullPointerException if the key or value is {@code null}
     */
    public PropertyTreeEmitter entry(String key, String value) {
        Objects.requireNonNull(value);
        emitKey(key);
        emitter.stringValue(NodeContext.ENTRY_VALUE, value);
        contexts.push(NodeContext.ENTRY_KEY);
        return this;
    }

    /**
     * Emits the property key and an explicit {@code null} value to the underlying
     * emitter.
     *
     * @param key the non-null property key
     * @return this property tree emitter
     * @throws NullPointerException  if the key is {@code null}
     * @throws IllegalStateException if the current context does not accept a map
     *                               key
     * @since 1.1.0
     */
    public PropertyTreeEmitter nullEntry(String key) {
        Objects.requireNonNull(key, "Property key must not be null.");

        var context = contexts.peek();
        if (context != NodeContext.FIRST_ENTRY_KEY && context != NodeContext.ENTRY_KEY) {
            throw new IllegalStateException();
        }

        emitter.stringValue(context, key);
        emitter.nullValue(NodeContext.ENTRY_VALUE);

        if (context == NodeContext.FIRST_ENTRY_KEY) {
            contexts.pop();
            contexts.push(NodeContext.ENTRY_KEY);
        }
        return this;
    }

    /**
     * Emits a boolean-valued property.
     *
     * @param key   the property key
     * @param value the property value
     * @return this property tree emitter
     * @throws NullPointerException if the key is {@code null}
     */
    public PropertyTreeEmitter entry(String key, boolean value) {
        emitKey(key);
        emitter.booleanValue(NodeContext.ENTRY_VALUE, value);
        contexts.push(NodeContext.ENTRY_KEY);
        return this;
    }

    /**
     * Emits a numeric property with a {@code int} value.
     *
     * @param key   the property key
     * @param value the property value
     * @return this property tree emitter
     * @throws NullPointerException if the key is {@code null}
     */
    public PropertyTreeEmitter entry(String key, int value) {
        emitKey(key);
        emitter.numericValue(NodeContext.ENTRY_VALUE, value);
        contexts.push(NodeContext.ENTRY_KEY);
        return this;
    }

    /**
     * Emits a numeric property with a {@code long} value.
     *
     * @param key   the property key
     * @param value the property value
     * @return this property tree emitter
     * @throws NullPointerException if the key is {@code null}
     */
    public PropertyTreeEmitter entry(String key, long value) {
        emitKey(key);
        emitter.numericValue(NodeContext.ENTRY_VALUE, value);
        contexts.push(NodeContext.ENTRY_KEY);
        return this;
    }

    /**
     * Emits a numeric property with a {@link BigInteger} value.
     *
     * @param key   the property key
     * @param value the property value
     * @return this property tree emitter
     * @throws NullPointerException if the key or value is {@code null}
     */
    public PropertyTreeEmitter entry(String key, BigInteger value) {
        Objects.requireNonNull(value);
        emitKey(key);
        emitter.numericValue(NodeContext.ENTRY_VALUE, value);
        contexts.push(NodeContext.ENTRY_KEY);
        return this;
    }

    /**
     * Emits a numeric property with a {@code float} value.
     *
     * @param key   the property key
     * @param value the property value
     * @return this property tree emitter
     * @throws NullPointerException if the key is {@code null}
     */
    public PropertyTreeEmitter entry(String key, float value) {
        emitKey(key);
        emitter.numericValue(NodeContext.ENTRY_VALUE, value);
        contexts.push(NodeContext.ENTRY_KEY);
        return this;
    }

    /**
     * Emits a numeric property with a {@code double} value.
     *
     * @param key   the property key
     * @param value the property value
     * @return this property tree emitter
     * @throws NullPointerException if the key is {@code null}
     */
    public PropertyTreeEmitter entry(String key, double value) {
        emitKey(key);
        emitter.numericValue(NodeContext.ENTRY_VALUE, value);
        contexts.push(NodeContext.ENTRY_KEY);
        return this;
    }

    /**
     * Emits a numeric property with a {@link BigDecimal} value.
     *
     * @param key   the property key
     * @param value the property value
     * @return this property tree emitter
     * @throws NullPointerException if the key or value is {@code null}
     */
    public PropertyTreeEmitter entry(String key, BigDecimal value) {
        Objects.requireNonNull(value);
        emitKey(key);
        emitter.numericValue(NodeContext.ENTRY_VALUE, value);
        contexts.push(NodeContext.ENTRY_KEY);
        return this;
    }

    /**
     * Begins a sequence with an unspecified dimension.
     *
     * @return this property tree emitter
     */
    public PropertyTreeEmitter beginSequence() {
        return beginSequence(-1);
    }

    /**
     * Begins a sequence with the specified dimension.
     *
     * @param dimension the number of elements, or {@code -1} if unknown
     * @return this property tree emitter
     */
    public PropertyTreeEmitter beginSequence(int dimension) {
        emitter.beginSequence(contexts.peek(), dimension);
        contexts.push(NodeContext.FIRST_ELEMENT);
        return this;
    }

    /**
     * Begins a nested sequence as the value associated with the specified key.
     *
     * @param key the property key
     * @return this property tree emitter
     * @throws IllegalStateException if the current context does not accept a map
     *                               key
     * @throws NullPointerException  if the key is {@code null}
     */
    public PropertyTreeEmitter beginSequence(String key) {
        return beginSequence(key, -1);
    }

    /**
     * Begins a nested sequence as the value associated with the specified key.
     *
     * @param key       the property key
     * @param dimension the number of elements, or {@code -1} if unknown
     * @return this property tree emitter
     * @throws IllegalStateException if the current context does not accept a map
     *                               key
     * @throws NullPointerException  if the key is {@code null}
     */
    public PropertyTreeEmitter beginSequence(String key, int dimension) {
        if (NodeContext.ENTRY_KEY != contexts.peek() && NodeContext.FIRST_ENTRY_KEY != contexts.peek()) {
            throw new IllegalStateException();
        }
        emitKey(key);
        contexts.push(NodeContext.ENTRY_VALUE);
        beginSequence(dimension);
        return this;
    }

    /**
     * Ends the current sequence.
     *
     * @return this property tree emitter
     * @throws IllegalStateException if the current context is not inside a sequence
     */
    public PropertyTreeEmitter endSequence() {
        if (NodeContext.ELEMENT != contexts.peek() && NodeContext.FIRST_ELEMENT != contexts.peek()) {
            throw new IllegalStateException();
        }
        contexts.pop();
        emitter.endSequence(contexts.peek());
        if (NodeContext.ENTRY_VALUE == contexts.peek()) {
            contexts.pop();
            contexts.push(NodeContext.ENTRY_KEY);
        } else if (NodeContext.FIRST_ELEMENT == contexts.peek()) {
            contexts.pop();
            contexts.push(NodeContext.ELEMENT);
        }
        return this;
    }

    /**
     * Emits an explicit {@code null} element in the current sequence.
     *
     * @return this property tree emitter
     * @throws IllegalStateException if the current context is not inside a sequence
     * @since 1.1.0
     */
    public PropertyTreeEmitter nullElement() {
        var context = contexts.peek();
        if (context != NodeContext.FIRST_ELEMENT && context != NodeContext.ELEMENT) {
            throw new IllegalStateException();
        }
        emitter.nullValue(context);
        if (context == NodeContext.FIRST_ELEMENT) {
            contexts.pop();
            contexts.push(NodeContext.ELEMENT);
        }
        return this;
    }

    /**
     * Emits a string element in the current sequence.
     *
     * @param element the element value
     * @return this property tree emitter
     * @throws NullPointerException if the element is {@code null}
     */
    public PropertyTreeEmitter element(String element) {
        emitter.stringValue(contexts.peek(), Objects.requireNonNull(element));
        if (NodeContext.FIRST_ELEMENT == contexts.peek()) {
            contexts.pop();
            contexts.push(NodeContext.ELEMENT);
        }
        return this;
    }

    /**
     * Emits a numeric element with a {@code int} value in the current sequence.
     *
     * @param element the element value
     * @return this property tree emitter
     */
    public PropertyTreeEmitter element(int element) {
        emitter.numericValue(contexts.peek(), element);
        if (NodeContext.FIRST_ELEMENT == contexts.peek()) {
            contexts.pop();
            contexts.push(NodeContext.ELEMENT);
        }
        return this;
    }

    /**
     * Emits a numeric element with a {@code long} value in the current sequence.
     *
     * @param element the element value
     * @return this property tree emitter
     */
    public PropertyTreeEmitter element(long element) {
        emitter.numericValue(contexts.peek(), element);
        if (NodeContext.FIRST_ELEMENT == contexts.peek()) {
            contexts.pop();
            contexts.push(NodeContext.ELEMENT);
        }
        return this;
    }

    /**
     * Emits a numeric element with a {@link BigInteger} value in the current
     * sequence.
     *
     * @param element the element value
     * @return this property tree emitter
     * @throws NullPointerException if the element is {@code null}
     */
    public PropertyTreeEmitter element(BigInteger element) {
        emitter.numericValue(contexts.peek(), Objects.requireNonNull(element));
        if (NodeContext.FIRST_ELEMENT == contexts.peek()) {
            contexts.pop();
            contexts.push(NodeContext.ELEMENT);
        }
        return this;
    }

    /**
     * Emits a numeric element with a {@code float} value in the current sequence.
     *
     * @param element the element value
     * @return this property tree emitter
     */
    public PropertyTreeEmitter element(float element) {
        emitter.numericValue(contexts.peek(), element);
        if (NodeContext.FIRST_ELEMENT == contexts.peek()) {
            contexts.pop();
            contexts.push(NodeContext.ELEMENT);
        }
        return this;
    }

    /**
     * Emits a numeric element with a {@code double} value in the current sequence.
     *
     * @param element the element value
     * @return this property tree emitter
     */
    public PropertyTreeEmitter element(double element) {
        emitter.numericValue(contexts.peek(), element);
        if (NodeContext.FIRST_ELEMENT == contexts.peek()) {
            contexts.pop();
            contexts.push(NodeContext.ELEMENT);
        }
        return this;
    }

    /**
     * Emits a numeric element with a {@link BigDecimal} value in the current
     * sequence.
     *
     * @param element the element value
     * @return this property tree emitter
     * @throws NullPointerException if the element is {@code null}
     */
    public PropertyTreeEmitter element(BigDecimal element) {
        emitter.numericValue(contexts.peek(), Objects.requireNonNull(element));
        if (NodeContext.FIRST_ELEMENT == contexts.peek()) {
            contexts.pop();
            contexts.push(NodeContext.ELEMENT);
        }
        return this;
    }

    /**
     * Emits a boolean element in the current sequence.
     *
     * @param element the element value
     * @return this property tree emitter
     */
    public PropertyTreeEmitter element(boolean element) {
        emitter.booleanValue(contexts.peek(), element);
        if (NodeContext.FIRST_ELEMENT == contexts.peek()) {
            contexts.pop();
            contexts.push(NodeContext.ELEMENT);
        }
        return this;
    }

    /**
     * Emits a non-null string property by mapping the supplied object to a string.
     * The property is omitted if the object or mapped value is {@code null}.
     *
     * @param <T>    the input object type
     * @param key    the property key
     * @param object the object to map
     * @param map    the function that converts the object to a string
     * @return this property tree emitter
     * @since 1.1.0
     */
    public <T> PropertyTreeEmitter mapString(String key, T object, Function<T, String> map) {
        Objects.requireNonNull(key);
        var value = map(object, map);
        if (value == null) {
            return this;
        }
        entry(key, value);
        return this;
    }

    /**
     * Emits a non-null string property using the supplied value. The property is
     * omitted if the supplied value is {@code null}.
     *
     * @param key      the property key
     * @param supplier the supplier of the string value
     * @return this property tree emitter
     * @since 1.1.0
     */
    public PropertyTreeEmitter mapString(String key, Supplier<String> supplier) {
        Objects.requireNonNull(key);
        var value = supplier.get();
        if (value == null) {
            return this;
        }
        entry(key, value);
        return this;
    }

    /**
     * Emits a non-null integer property by mapping the supplied object to an
     * integer. The property is omitted if the object or mapped value is
     * {@code null}.
     *
     * @param <T>    the input object type
     * @param key    the property key
     * @param object the object to map
     * @param map    the function that converts the object to an integer
     * @return this property tree emitter
     * @since 1.1.0
     */
    public <T> PropertyTreeEmitter mapInteger(String key, T object, Function<T, Integer> map) {
        Objects.requireNonNull(key);
        var value = map(object, map);
        if (value == null) {
            return this;
        }
        entry(key, value);
        return this;
    }

    /**
     * Emits a non-null integer property using the supplied value. The property is
     * omitted if the supplied value is {@code null}.
     *
     * @param key      the property key
     * @param supplier the supplier of the integer value
     * @return this property tree emitter
     * @since 1.1.0
     */
    public PropertyTreeEmitter mapInteger(String key, Supplier<Integer> supplier) {
        Objects.requireNonNull(key);
        var value = supplier.get();
        if (value == null) {
            return this;
        }
        entry(key, value);
        return this;
    }

    /**
     * Emits a non-null long property by mapping the supplied object to a long. The
     * property is omitted if the object or mapped value is {@code null}.
     *
     * @param <T>    the input object type
     * @param key    the property key
     * @param object the object to map
     * @param map    the function that converts the object to a long
     * @return this property tree emitter
     * @since 1.1.0
     */
    public <T> PropertyTreeEmitter mapLong(String key, T object, Function<T, Long> map) {
        Objects.requireNonNull(key);
        var value = map(object, map);
        if (value == null) {
            return this;
        }
        entry(key, value);
        return this;
    }

    /**
     * Emits a non-null long property using the supplied value. The property is
     * omitted if the supplied value is {@code null}.
     *
     * @param key      the property key
     * @param supplier the supplier of the long value
     * @return this property tree emitter
     * @since 1.1.0
     */
    public PropertyTreeEmitter mapLong(String key, Supplier<Long> supplier) {
        Objects.requireNonNull(key);
        var value = supplier.get();
        if (value == null) {
            return this;
        }
        entry(key, value);
        return this;
    }

    /**
     * Emits a non-null BigInteger property by mapping the supplied object to a
     * BigInteger. The property is omitted if the object or mapped value is
     * {@code null}.
     *
     * @param <T>    the input object type
     * @param key    the property key
     * @param object the object to map
     * @param map    the function that converts the object to a BigInteger
     * @return this property tree emitter
     * @since 1.1.0
     */
    public <T> PropertyTreeEmitter mapBigInteger(String key, T object, Function<T, BigInteger> map) {
        Objects.requireNonNull(key);
        var value = map(object, map);
        if (value == null) {
            return this;
        }
        entry(key, value);
        return this;
    }

    /**
     * Emits a non-null BigInteger property using the supplied value. The property
     * is omitted if the supplied value is {@code null}.
     *
     * @param key      the property key
     * @param supplier the supplier of the BigInteger value
     * @return this property tree emitter
     * @since 1.1.0
     */
    public PropertyTreeEmitter mapBigInteger(String key, Supplier<BigInteger> supplier) {
        Objects.requireNonNull(key);
        var value = supplier.get();
        if (value == null) {
            return this;
        }
        entry(key, value);
        return this;
    }

    /**
     * Emits a non-null float property by mapping the supplied object to a float.
     * The property is omitted if the object or mapped value is {@code null}.
     *
     * @param <T>    the input object type
     * @param key    the property key
     * @param object the object to map
     * @param map    the function that converts the object to a float
     * @return this property tree emitter
     * @since 1.1.0
     */
    public <T> PropertyTreeEmitter mapFloat(String key, T object, Function<T, Float> map) {
        Objects.requireNonNull(key);
        var value = map(object, map);
        if (value == null) {
            return this;
        }
        entry(key, value);
        return this;
    }

    /**
     * Emits a non-null float property using the supplied value. The property is
     * omitted if the supplied value is {@code null}.
     *
     * @param key      the property key
     * @param supplier the supplier of the float value
     * @return this property tree emitter
     * @since 1.1.0
     */
    public PropertyTreeEmitter mapFloat(String key, Supplier<Float> supplier) {
        Objects.requireNonNull(key);
        var value = supplier.get();
        if (value == null) {
            return this;
        }
        entry(key, value);
        return this;
    }

    /**
     * Emits a non-null double property by mapping the supplied object to a double.
     * The property is omitted if the object or mapped value is {@code null}.
     *
     * @param <T>    the input object type
     * @param key    the property key
     * @param object the object to map
     * @param map    the function that converts the object to a double
     * @return this property tree emitter
     * @since 1.1.0
     */
    public <T> PropertyTreeEmitter mapDouble(String key, T object, Function<T, Double> map) {
        Objects.requireNonNull(key);
        var value = map(object, map);
        if (value == null) {
            return this;
        }
        entry(key, value);
        return this;
    }

    /**
     * Emits a non-null double property using the supplied value. The property is
     * omitted if the supplied value is {@code null}.
     *
     * @param key      the property key
     * @param supplier the supplier of the double value
     * @return this property tree emitter
     * @since 1.1.0
     */
    public PropertyTreeEmitter mapDouble(String key, Supplier<Double> supplier) {
        Objects.requireNonNull(key);
        var value = supplier.get();
        if (value == null) {
            return this;
        }
        entry(key, value);
        return this;
    }

    /**
     * Emits a non-null BigDecimal property by mapping the supplied object to a
     * BigDecimal. The property is omitted if the object or mapped value is
     * {@code null}.
     *
     * @param <T>    the input object type
     * @param key    the property key
     * @param object the object to map
     * @param map    the function that converts the object to a BigDecimal
     * @return this property tree emitter
     * @since 1.1.0
     */
    public <T> PropertyTreeEmitter mapBigDecimal(String key, T object, Function<T, BigDecimal> map) {
        Objects.requireNonNull(key);
        var value = map(object, map);
        if (value == null) {
            return this;
        }
        entry(key, value);
        return this;
    }

    /**
     * Emits a non-null BigDecimal property using the supplied value. The property
     * is omitted if the supplied value is {@code null}.
     *
     * @param key      the property key
     * @param supplier the supplier of the BigDecimal value
     * @return this property tree emitter
     * @since 1.1.0
     */
    public PropertyTreeEmitter mapBigDecimal(String key, Supplier<BigDecimal> supplier) {
        Objects.requireNonNull(key);
        var value = supplier.get();
        if (value == null) {
            return this;
        }
        entry(key, value);
        return this;
    }

    /**
     * Emits a non-null boolean property by mapping the supplied object to a
     * boolean. The property is omitted if the object or mapped value is
     * {@code null}.
     *
     * @param <T>    the input object type
     * @param key    the property key
     * @param object the object to map
     * @param map    the function that converts the object to a boolean
     * @return this property tree emitter
     * @since 1.1.0
     */
    public <T> PropertyTreeEmitter mapBoolean(String key, T object, Function<T, Boolean> map) {
        Objects.requireNonNull(key);
        var value = map(object, map);
        if (value == null) {
            return this;
        }
        entry(key, value);
        return this;
    }

    /**
     * Emits a non-null boolean property using the supplied value. The property is
     * omitted if the supplied value is {@code null}.
     *
     * @param key      the property key
     * @param supplier the supplier of the boolean value
     * @return this property tree emitter
     * @since 1.1.0
     */
    public PropertyTreeEmitter mapBoolean(String key, Supplier<Boolean> supplier) {
        Objects.requireNonNull(key);
        var value = supplier.get();
        if (value == null) {
            return this;
        }
        entry(key, value);
        return this;
    }

    /**
     * @deprecated Use
     *             {@code PropertyTreeEmitter#mapString(String, Object, Function)}
     *             instead
     * 
     *             Emits a string property by mapping the supplied object to a
     *             string. The property is omitted if the object or mapped value is
     *             {@code null}.
     *
     * @param <T>    the input object type
     * @param key    the property key
     * @param object the object to map
     * @param map    the function that converts the object to a string
     * @return this property tree emitter
     */
    @Deprecated
    public <T> PropertyTreeEmitter entry(String key, T object, Function<T, String> map) {
        return mapString(key, object, map);
    }

    private void emitKey(String key) {
        Objects.requireNonNull(key);
        emitter.stringValue(contexts.pop(), key);
    }

    private static <T, R> R map(T object, Function<T, R> map) {
        if (object == null) {
            return null;
        }
        return map.apply(object);
    }
}
