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
package com.apicatalog.tree.io.jakarta;

import java.io.Closeable;
import java.io.Flushable;
import java.io.IOException;
import java.io.OutputStream;
import java.io.Writer;
import java.math.BigDecimal;
import java.math.BigInteger;
import java.util.function.Function;

import com.apicatalog.tree.io.Tree.Features;
import com.apicatalog.tree.io.Tree.NodeContext;
import com.apicatalog.tree.io.TreeEmitter;
import com.apicatalog.tree.io.TreeProcessor;

import jakarta.json.stream.JsonGenerator;
import jakarta.json.stream.JsonGeneratorFactory;

/**
 * A specialized class that serializes any tree-like source to a JSON document
 * using the Jakarta JSON-P streaming API ({@link JsonGenerator}).
 * <p>
 * This class implements {@link TreeEmitter} and {@link TreeProcessor}, allowing
 * it to process tree events and write the corresponding JSON tokens directly to
 * the provided {@code JsonGenerator}.
 * </p>
 * <p>
 * This class is stateful and intended for a single serialization task, as it
 * operates on a forward-only stream writer. Since standard JSON does not
 * support a native binary type, binary data can only be processed if an encoder
 * (e.g., for Base64) is supplied during construction.
 * </p>
 */
public final class JakartaEmitter implements TreeEmitter, TreeProcessor, Flushable, Closeable {

    private final JsonGenerator writer;
    private final Function<byte[], String> encoder;

    /**
     * Constructs a new writer that will output to the given {@link JsonGenerator}.
     * Binary data is not supported with this constructor.
     *
     * @param writer the Jakarta JSON generator to write to, must not be
     *               {@code null}
     */
    public JakartaEmitter(JsonGenerator writer) {
        this(writer, null);
    }

    /**
     * Constructs a new writer that will output to the given {@link JsonGenerator}
     * with custom handling for binary data.
     *
     * @param writer  the Jakarta JSON generator to write to, must not be
     *                {@code null}
     * @param encoder a function to convert byte arrays into a {@link String}
     *                representation (e.g., Base64); if {@code null}, binary data is
     *                not supported
     */
    public JakartaEmitter(JsonGenerator writer, Function<byte[], String> encoder) {
        this.writer = writer;
        this.encoder = encoder;
    }

    /**
     * Creates a new emitter that writes JSON output to the specified output stream.
     *
     * @param os      the output stream to write to
     * @param factory the Jakarta JSON generator factory
     * @return a new JSON emitter
     */
    public static JakartaEmitter newEmitter(OutputStream os, JsonGeneratorFactory factory) {
        return new JakartaEmitter(factory.createGenerator(os));
    }

    /**
     * Creates a new emitter that writes JSON output to the specified character
     * writer.
     *
     * @param writer  the character writer to write to
     * @param factory the Jakarta JSON generator factory
     * @return a new JSON emitter
     */
    public static JakartaEmitter newEmitter(Writer writer, JsonGeneratorFactory factory) {
        return new JakartaEmitter(factory.createGenerator(writer));
    }

    @Override
    public Features features() {
        return JakartaAdapter.FEATURES;
    }

    /**
     * {@inheritDoc}
     * <p>
     * Writes a JSON {@code null} literal.
     * </p>
     */
    @Override
    public void nullValue(NodeContext context) {
        if (context == NodeContext.ENTRY_KEY || context == NodeContext.FIRST_ENTRY_KEY) {
            throw new IllegalStateException();
        }
        writer.writeNull();
    }

    /**
     * {@inheritDoc}
     * <p>
     * Writes a JSON boolean literal ({@code true} or {@code false}).
     * </p>
     */
    @Override
    public void booleanValue(NodeContext context, boolean node) {
        if (context == NodeContext.ENTRY_KEY || context == NodeContext.FIRST_ENTRY_KEY) {
            throw new IllegalStateException();
        }
        writer.write(node);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Writes a JSON object key when the current context represents an entry key;
     * otherwise, writes a JSON string value.
     * </p>
     */
    @Override
    public void stringValue(NodeContext context, String node) {
        if (context == NodeContext.ENTRY_KEY || context == NodeContext.FIRST_ENTRY_KEY) {
            writer.writeKey(node);
            return;
        }
        writer.write(node);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Writes a JSON number.
     * </p>
     */
    @Override
    public void numericValue(NodeContext context, long node) {
        if (context == NodeContext.ENTRY_KEY || context == NodeContext.FIRST_ENTRY_KEY) {
            throw new IllegalStateException();
        }
        writer.write(node);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Writes a JSON number.
     * </p>
     */
    @Override
    public void numericValue(NodeContext context, BigInteger node) {
        if (context == NodeContext.ENTRY_KEY || context == NodeContext.FIRST_ENTRY_KEY) {
            throw new IllegalStateException();
        }
        writer.write(node);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Writes a JSON number.
     * </p>
     */
    @Override
    public void numericValue(NodeContext context, double node) {
        if (context == NodeContext.ENTRY_KEY || context == NodeContext.FIRST_ENTRY_KEY) {
            throw new IllegalStateException();
        }
        writer.write(node);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Writes a JSON number.
     * </p>
     */
    @Override
    public void numericValue(NodeContext context, BigDecimal node) {
        if (context == NodeContext.ENTRY_KEY || context == NodeContext.FIRST_ENTRY_KEY) {
            throw new IllegalStateException();
        }
        writer.write(node);
    }

    /**
     * {@inheritDoc}
     * <p>
     * Encodes the byte array as a string using the provided encoder function and
     * writes it as a JSON string.
     * </p>
     * 
     * @throws UnsupportedOperationException if no encoder was provided during
     *                                       construction
     */
    @Override
    public void binaryValue(NodeContext context, byte[] node) {
        if (context == NodeContext.ENTRY_KEY || context == NodeContext.FIRST_ENTRY_KEY) {
            throw new IllegalStateException();
        }
        if (encoder == null) {
            throw new UnsupportedOperationException("Binary values are not supported without a configured encoder.");
        }
        writer.write(encoder.apply(node));
    }

    /**
     * {@inheritDoc}
     * <p>
     * Writes a JSON start-object token (<code>{</code>).
     * </p>
     */
    @Override
    public void beginMap(NodeContext context, long dimension) {
        if (context == NodeContext.ENTRY_KEY || context == NodeContext.FIRST_ENTRY_KEY) {
            throw new IllegalStateException();
        }
        writer.writeStartObject();
    }

    /**
     * {@inheritDoc}
     * <p>
     * Writes a JSON start-array token ({@code '['}).
     * </p>
     * 
     */
    @Override
    public void beginSequence(NodeContext context, long dimension) {
        if (context == NodeContext.ENTRY_KEY || context == NodeContext.FIRST_ENTRY_KEY) {
            throw new IllegalStateException();
        }
        writer.writeStartArray();
    }

    /**
     * {@inheritDoc}
     * <p>
     * Writes a JSON end token (<code>}</code> or <code>]</code>) to close the
     * current object or array context.
     * </p>
     * 
     */
    @Override
    public void endMap(NodeContext context) {
        if (context == NodeContext.ENTRY_KEY || context == NodeContext.FIRST_ENTRY_KEY) {
            throw new IllegalStateException();
        }
        writer.writeEnd();
    }

    /**
     * {@inheritDoc}
     * <p>
     * Writes a JSON end-array token ({@code ']'}).
     * </p>
     * 
     */
    @Override
    public void endSequence(NodeContext context) {
        if (context == NodeContext.ENTRY_KEY || context == NodeContext.FIRST_ENTRY_KEY) {
            throw new IllegalStateException();
        }
        writer.writeEnd();
    }

    /**
     * Closes the underlying Jakarta JSON generator.
     *
     * @throws IOException if an I/O error occurs while closing the generator
     */
    @Override
    public void close() throws IOException {
        writer.close();
    }

    /**
     * Flushes the underlying Jakarta JSON generator.
     *
     * @throws IOException if an I/O error occurs while flushing the generator
     */
    @Override
    public void flush() throws IOException {
        writer.flush();
    }
}
