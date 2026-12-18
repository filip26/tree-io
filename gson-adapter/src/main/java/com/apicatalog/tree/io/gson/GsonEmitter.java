/*
 * Copyright 2026 the original author or authors.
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
package com.apicatalog.tree.io.gson;

import java.io.Closeable;
import java.io.Flushable;
import java.io.IOException;
import java.io.OutputStream;
import java.io.OutputStreamWriter;
import java.io.UncheckedIOException;
import java.io.Writer;
import java.math.BigDecimal;
import java.math.BigInteger;
import java.nio.charset.StandardCharsets;

import com.apicatalog.tree.io.Tree.Features;
import com.apicatalog.tree.io.Tree.NodeContext;
import com.apicatalog.tree.io.TreeEmitter;
import com.apicatalog.tree.io.TreeProcessor;
import com.google.gson.Gson;
import com.google.gson.stream.JsonWriter;

/**
 * A specialized class that serializes any tree-like source to a JSON document
 * using the Gson streaming API ({@link JsonWriter}).
 * <p>
 * This class is stateful and intended for a single serialization task, as it
 * operates on a forward-only stream writer.
 * </p>
 */
public final class GsonEmitter implements TreeEmitter, TreeProcessor, Flushable, Closeable {

    private final JsonWriter writer;

    /**
     * Constructs a new emitter that will output to the given {@link JsonWriter}.
     *
     * @param writer the Gson JSON writer to write to, must not be {@code null}
     */
    public GsonEmitter(JsonWriter writer) {
        this.writer = writer;
    }

    /**
     * Creates a new emitter writing UTF-8 encoded JSON to the given stream,
     * configured as the given {@link Gson} instance: formatting, HTML escaping,
     * serialization of {@code null} object members, strictness and the
     * non-executable prefix are taken from it (see {@link Gson#newJsonWriter}).
     * <p>
     * Note that Gson's defaults ({@code new Gson()}) drop object members with a
     * {@code null} value and escape HTML characters, as
     * {@link Gson#toJson(Object)} does.
     * </p>
     *
     * @param os   the output stream to write to
     * @param gson the Gson instance whose settings are used to write the
     *             document
     * @return a new emitter instance
     * @throws IOException if the non-executable prefix cannot be written
     */
    public static GsonEmitter newEmitter(OutputStream os, Gson gson) throws IOException {
        return newEmitter(new OutputStreamWriter(os, StandardCharsets.UTF_8), gson);
    }

    /**
     * Creates a new emitter writing JSON to the given writer, configured as the
     * given {@link Gson} instance (see {@link #newEmitter(OutputStream, Gson)}).
     *
     * @param writer the writer to write to
     * @param gson   the Gson instance whose settings are used to write the
     *               document
     * @return a new emitter instance
     * @throws IOException if the non-executable prefix cannot be written
     */
    public static GsonEmitter newEmitter(Writer writer, Gson gson) throws IOException {
        return new GsonEmitter(gson.newJsonWriter(writer));
    }

    @Override
    public Features features() {
        return GsonAdapter.FEATURES;
    }

    /**
     * {@inheritDoc}
     * <p>
     * Writes a JSON start-object token (<code>{</code>).
     * </p>
     */
    @Override
    public void beginMap(NodeContext context, long dimension) {
        requireValue(context);
        try {
            writer.beginObject();
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    /**
     * {@inheritDoc}
     * <p>
     * Writes a JSON end-object token (<code>}</code>).
     * </p>
     */
    @Override
    public void endMap(NodeContext context) {
        try {
            writer.endObject();
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    /**
     * {@inheritDoc}
     * <p>
     * Writes a JSON start-array token ({@code '['}).
     * </p>
     */
    @Override
    public void beginSequence(NodeContext context, long dimension) {
        requireValue(context);
        try {
            writer.beginArray();
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    /**
     * {@inheritDoc}
     * <p>
     * Writes a JSON end-array token ({@code ']'}).
     * </p>
     */
    @Override
    public void endSequence(NodeContext context) {
        try {
            writer.endArray();
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    /**
     * {@inheritDoc}
     * <p>
     * Writes a JSON {@code null} literal.
     * </p>
     */
    @Override
    public void nullValue(NodeContext context) {
        requireValue(context);
        try {
            writer.nullValue();
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    /**
     * {@inheritDoc}
     * <p>
     * Writes a JSON boolean literal ({@code true} or {@code false}).
     * </p>
     */
    @Override
    public void booleanValue(NodeContext context, boolean value) {
        requireValue(context);
        try {
            writer.value(value);
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    /**
     * {@inheritDoc}
     * <p>
     * Writes a JSON member name if the current context is an entry key, otherwise
     * writes a JSON string value.
     * </p>
     */
    @Override
    public void stringValue(NodeContext context, String value) {
        try {
            if (isKey(context)) {
                writer.name(value);
                return;
            }
            writer.value(value);
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    /**
     * {@inheritDoc}
     * <p>
     * Writes a JSON number.
     * </p>
     */
    @Override
    public void numericValue(NodeContext context, long value) {
        requireValue(context);
        try {
            writer.value(value);
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    /**
     * {@inheritDoc}
     * <p>
     * Writes a JSON number.
     * </p>
     */
    @Override
    public void numericValue(NodeContext context, BigInteger value) {
        requireValue(context);
        try {
            writer.value(value);
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    /**
     * {@inheritDoc}
     * <p>
     * Writes a JSON number.
     * </p>
     */
    @Override
    public void numericValue(NodeContext context, double value) {
        requireValue(context);
        try {
            writer.value(value);
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    /**
     * {@inheritDoc}
     * <p>
     * Writes a JSON number.
     * </p>
     */
    @Override
    public void numericValue(NodeContext context, BigDecimal value) {
        requireValue(context);
        try {
            writer.value(value);
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    /**
     * {@inheritDoc}
     * <p>
     * This operation is not supported, as standard JSON does not have a native
     * binary type.
     * </p>
     *
     * @throws UnsupportedOperationException always
     */
    @Override
    public void binaryValue(NodeContext context, byte[] value) {
        throw new UnsupportedOperationException("JSON does not support a native binary type.");
    }

    @Override
    public void close() throws IOException {
        writer.close();
    }

    @Override
    public void flush() throws IOException {
        writer.flush();
    }

    private static boolean isKey(NodeContext context) {
        return context == NodeContext.ENTRY_KEY || context == NodeContext.FIRST_ENTRY_KEY;
    }

    private static void requireValue(NodeContext context) {
        if (isKey(context)) {
            throw new IllegalStateException("Only string keys are supported, context=" + context);
        }
    }
}
