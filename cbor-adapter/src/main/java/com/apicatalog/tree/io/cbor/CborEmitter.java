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
package com.apicatalog.tree.io.cbor;

import java.io.Closeable;
import java.io.Flushable;
import java.io.IOException;
import java.io.OutputStream;
import java.io.UncheckedIOException;
import java.math.BigDecimal;
import java.math.BigInteger;
import java.nio.charset.StandardCharsets;
import java.util.ArrayDeque;
import java.util.Arrays;
import java.util.Deque;

import com.apicatalog.tree.io.Tree.Features;
import com.apicatalog.tree.io.Tree.NodeContext;
import com.apicatalog.tree.io.TreeEmitter;
import com.apicatalog.tree.io.TreeProcessor;

import co.nstant.in.cbor.model.AdditionalInformation;
import co.nstant.in.cbor.model.MajorType;

/**
 * Emits tree events as Concise Binary Object Representation (CBOR) data items
 * to an underlying {@link OutputStream}.
 */
public final class CborEmitter implements TreeEmitter, TreeProcessor, Flushable, Closeable {

    private enum Structure {
        FINITE_MAP,
        FINITE_SEQUENCE,
        UNBOUNDED_MAP,
        UNBOUNDED_SEQUENCE
    };

    private static final byte BREAK = (byte) 0xFF;
    private static final byte NULL = (byte) 0xF6;
    private static final byte TRUE = (byte) 0xF5;
    private static final byte FALSE = (byte) 0xF4;

    private static final byte UNICODE_STRING = (byte) (MajorType.UNICODE_STRING.getValue() << 5);
    private static final byte BYTE_STRING = (byte) (MajorType.BYTE_STRING.getValue() << 5);
    private static final byte UNSIGNED_INTEGER = (byte) (MajorType.UNSIGNED_INTEGER.getValue() << 5);
    private static final byte NEGATIVE_INTEGER = (byte) (MajorType.NEGATIVE_INTEGER.getValue() << 5);
    private static final byte TAG = (byte) (MajorType.TAG.getValue() << 5);
    private static final byte MAP = (byte) (MajorType.MAP.getValue() << 5);
    private static final byte ARRAY = (byte) (MajorType.ARRAY.getValue() << 5);

    private final Deque<Structure> stack;
    private final OutputStream os;

    /**
     * Creates a new CBOR emitter writing to the specified output stream.
     *
     * @param os the target output stream for encoded CBOR bytes
     */
    public CborEmitter(OutputStream os) {
        this.stack = new ArrayDeque<>();
        this.os = os;
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public Features features() {
        return CborAdapter.FEATURES;
    }

    /**
     * Writes a CBOR {@code null} item ({@code 0xF6}).
     *
     * @param context the node context for the emitted value
     * @throws UncheckedIOException if an I/O error occurs while writing to the
     *                              stream
     */
    @Override
    public void nullValue(NodeContext context) {
        try {
            os.write(NULL);
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    /**
     * Writes a CBOR boolean item ({@code true} as {@code 0xF5}, {@code false} as
     * {@code 0xF4}).
     *
     * @param context the node context for the emitted value
     * @param value   the boolean value to emit
     * @throws UncheckedIOException if an I/O error occurs while writing to the
     *                              stream
     */
    @Override
    public void booleanValue(NodeContext context, boolean value) {
        try {
            os.write(value ? TRUE : FALSE);
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    /**
     * Writes a CBOR UTF-8 text string (major type 3).
     *
     * @param context the node context for the emitted value
     * @param value   the string value to encode as UTF-8
     * @throws UncheckedIOException if an I/O error occurs while writing to the
     *                              stream
     */
    @Override
    public void stringValue(NodeContext context, String value) {
        try {
            byte[] bytes = value.getBytes(StandardCharsets.UTF_8);
            writeMajorType(UNICODE_STRING, bytes.length);
            os.write(bytes);
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    /**
     * Writes a 64-bit signed integer as a CBOR unsigned integer (major type 0) if
     * non-negative, or negative integer (major type 1) if negative.
     *
     * @param context the node context for the emitted value
     * @param value   the integer value to emit
     * @throws UncheckedIOException if an I/O error occurs while writing to the
     *                              stream
     */
    @Override
    public void numericValue(NodeContext context, long value) {
        try {
            if (value < 0) {
                writeMajorType(NEGATIVE_INTEGER, Math.abs(-1L - value));
                return;
            }
            writeMajorType(UNSIGNED_INTEGER, value);

        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    /**
     * Writes an arbitrary-precision integer as a CBOR integer or tagged bignum (tag
     * 2 for non-negative bignums, tag 3 for negative bignums) when its bit length
     * exceeds 64 bits.
     *
     * @param context the node context for the emitted value
     * @param value   the big integer value to emit
     * @throws UncheckedIOException if an I/O error occurs while writing to the
     *                              stream
     */
    @Override
    public void numericValue(NodeContext context, BigInteger value) {
        if (value.signum() < 0) {
            // negative unsigned integer
            bigInteger(context, true, value.negate().subtract(BigInteger.ONE));
            return;
        }
        // unsigned integer
        bigInteger(context, false, value);
    }

    /**
     * Writes a value as an IEEE 754 half-precision (binary16) floating-point item.
     *
     * @param context the node context for the emitted value
     * @param value   the floating-point value to convert to float16
     * @throws UncheckedIOException if an I/O error occurs while writing to the
     *                              stream
     */
    public void float16Value(NodeContext context, float value) {
        try {

            int bits = Short.toUnsignedInt(Float.floatToFloat16(value));
            os.write(CborAdapter.IEEE_754_HALF_PRECISION_FLOAT);
            os.write((bits >> 8) & 0xFF);
            os.write(bits & 0xFF);

        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    /**
     * Writes a 32-bit single-precision (binary32) IEEE 754 floating-point item.
     *
     * @param context the node context for the emitted value
     * @param value   the single-precision floating-point value to emit
     * @throws UncheckedIOException if an I/O error occurs while writing to the
     *                              stream
     */
    public void numericValue(NodeContext context, float value) {
        try {
            int bits = Float.floatToRawIntBits(value);
            os.write(CborAdapter.IEEE_754_SINGLE_PRECISION_FLOAT);
            os.write((byte) ((bits >> 24) & 0xFF));
            os.write((byte) ((bits >> 16) & 0xFF));
            os.write((byte) ((bits >> 8) & 0xFF));
            os.write((byte) ((bits >> 0) & 0xFF));
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    /**
     * Writes a 64-bit double-precision (binary64) IEEE 754 floating-point item.
     *
     * @param context the node context for the emitted value
     * @param value   the double-precision floating-point value to emit
     * @throws UncheckedIOException if an I/O error occurs while writing to the
     *                              stream
     */
    @Override
    public void numericValue(NodeContext context, double value) {
        try {
            long bits = Double.doubleToRawLongBits(value);
            os.write(CborAdapter.IEEE_754_DOUBLE_PRECISION_FLOAT);
            os.write((byte) ((bits >> 56) & 0xFF));
            os.write((byte) ((bits >> 48) & 0xFF));
            os.write((byte) ((bits >> 40) & 0xFF));
            os.write((byte) ((bits >> 32) & 0xFF));
            os.write((byte) ((bits >> 24) & 0xFF));
            os.write((byte) ((bits >> 16) & 0xFF));
            os.write((byte) ((bits >> 8) & 0xFF));
            os.write((byte) ((bits >> 0) & 0xFF));
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    /**
     * Writes a {@link BigDecimal} as a CBOR decimal fraction (tag 4) containing a
     * two-element array of exponent ({@code -scale}) and mantissa
     * ({@code unscaledValue}).
     *
     * @param context the node context for the emitted value
     * @param value   the decimal value to emit
     * @throws UncheckedIOException if an I/O error occurs while writing to the
     *                              stream
     */
    @Override
    public void numericValue(NodeContext context, BigDecimal value) {
        try {
            os.write(CborAdapter.TAG_4);
            beginSequence(context, 2);
            numericValue(NodeContext.FIRST_ELEMENT, -value.scale());
            numericValue(NodeContext.ELEMENT, value.unscaledValue());
            endSequence(context);
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    /**
     * Writes a CBOR byte string (major type 2).
     *
     * @param context the node context for the emitted value
     * @param bytes   the raw bytes to emit
     * @throws UncheckedIOException if an I/O error occurs while writing to the
     *                              stream
     */
    @Override
    public void binaryValue(NodeContext context, byte[] bytes) {
        try {
            writeMajorType(BYTE_STRING, bytes.length);
            os.write(bytes);
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    /**
     * Begins a CBOR map (major type 5) with a definite entry count if
     * {@code dimension} is non-negative, or an indefinite-length map if
     * {@code dimension} is negative.
     *
     * @param context   the node context for the map
     * @param dimension the number of key-value pairs, or negative for indefinite
     *                  length
     * @throws UncheckedIOException if an I/O error occurs while writing to the
     *                              stream
     */
    @Override
    public void beginMap(NodeContext context, long dimension) {
        try {

            if (dimension < 0) {
                stack.push(Structure.UNBOUNDED_MAP);
                writeMajorType(MAP, AdditionalInformation.INDEFINITE.getValue());
                return;
            }

            stack.push(Structure.FINITE_MAP);
            writeMajorType(MAP, dimension);

        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    /**
     * Ends the current CBOR map, writing a {@code BREAK} stop code ({@code 0xFF})
     * if the map was started with an indefinite length.
     *
     * @param context the node context for the map
     * @throws IllegalStateException if the top of the structure stack is not a map
     * @throws UncheckedIOException  if an I/O error occurs while writing the break
     *                               byte
     */
    @Override
    public void endMap(NodeContext context) {
        if (stack.peek() == Structure.UNBOUNDED_MAP) {

            try {
                os.write(BREAK);
            } catch (IOException e) {
                throw new UncheckedIOException(e);
            }

        } else if (stack.peek() != Structure.FINITE_MAP) {
            throw new IllegalStateException();
        }
        stack.pop();
    }

    /**
     * Begins a CBOR array (major type 4) with a definite item count if
     * {@code dimension} is non-negative, or an indefinite-length array if
     * {@code dimension} is negative.
     *
     * @param context   the node context for the sequence
     * @param dimension the number of elements, or negative for indefinite length
     * @throws UncheckedIOException if an I/O error occurs while writing to the
     *                              stream
     */
    @Override
    public void beginSequence(NodeContext context, long dimension) {
        try {

            if (dimension < 0) {
                stack.push(Structure.UNBOUNDED_SEQUENCE);
                writeMajorType(ARRAY, AdditionalInformation.INDEFINITE.getValue());
                return;
            }

            stack.push(Structure.FINITE_SEQUENCE);
            writeMajorType(ARRAY, dimension);

        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    /**
     * Ends the current CBOR array, writing a {@code BREAK} stop code ({@code 0xFF})
     * if the array was started with an indefinite length.
     *
     * @param context the node context for the sequence
     * @throws IllegalStateException if the top of the structure stack is not a
     *                               sequence
     * @throws UncheckedIOException  if an I/O error occurs while writing the break
     *                               byte
     */
    @Override
    public void endSequence(NodeContext context) {
        if (stack.peek() == Structure.UNBOUNDED_SEQUENCE) {
            try {
                os.write(BREAK);
            } catch (IOException e) {
                throw new UncheckedIOException(e);
            }

        } else if (stack.peek() != Structure.FINITE_SEQUENCE) {
            throw new IllegalStateException();
        }
        stack.pop();
    }

    /**
     * Writes a CBOR semantic tag header (major type 6) preceding the tagged data
     * item.
     *
     * @param tag the tag number represented as an unsigned long
     * @throws UncheckedIOException if an I/O error occurs while writing to the
     *                              stream
     */
    public void tag(long tag) {
        try {
            writeMajorType(TAG, tag);
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    /**
     * Closes the underlying output stream.
     *
     * @throws IOException if an I/O error occurs while closing the stream
     */
    @Override
    public void close() throws IOException {
        os.close();
    }

    /**
     * Flushes the underlying output stream.
     *
     * @throws IOException if an I/O error occurs while flushing the stream
     */
    @Override
    public void flush() throws IOException {
        os.flush();
    }

    /**
     * Encodes an integer magnitude as a CBOR integer or tagged bignum. Values with
     * a bit length of at most 64 are encoded using major type 0 or 1; larger values
     * are encoded as byte strings preceded by tag 2 or 3.
     *
     * @param context    the node context for the emitted value
     * @param isNegative {@code true} to encode a negative integer, {@code false} to
     *                   encode a non-negative integer
     * @param value      the non-negative magnitude to encode
     * @throws UncheckedIOException if an I/O error occurs while writing to the
     *                              stream
     */
    private void bigInteger(NodeContext context, boolean isNegative, BigInteger value) {

        try {
            if (value.bitLength() <= 64) {
                var type = isNegative ? NEGATIVE_INTEGER : UNSIGNED_INTEGER;
                writeMajorType(type, value.longValue());
                return;
            }

            // big number tag
            os.write(isNegative ? CborAdapter.TAG_3 : CborAdapter.TAG_2);

            byte[] magnitude = unsignedMagnitude(value);

            writeMajorType(BYTE_STRING, magnitude.length);

            os.write(magnitude);

        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    /**
     * Writes a CBOR major type header and its argument using the shortest valid
     * additional-information encoding.
     *
     * @param type   the shifted CBOR major type byte
     * @param number the argument value to encode
     * @throws IOException if an I/O error occurs while writing to the stream
     */
    private void writeMajorType(int type, long number) throws IOException {

        var bits = Long.SIZE - Long.numberOfLeadingZeros(number);

        if (bits <= 8) {
            if (number < 24L) {
                os.write(type | (int) number);
                return;
            }

            os.write(type | AdditionalInformation.ONE_BYTE.getValue());
            os.write((int) number);
            return;
        }

        if (bits <= 16) {
            os.write(type | AdditionalInformation.TWO_BYTES.getValue());
            writeUint16((int) number);
            return;
        }

        if (bits <= 32) {
            os.write(type | AdditionalInformation.FOUR_BYTES.getValue());
            writeUint32((int) number);
            return;
        }

        os.write(type | AdditionalInformation.EIGHT_BYTES.getValue());
        writeUint64(number);
    }

    /**
     * Writes an unsigned 16-bit integer to the output stream in big-endian byte
     * order.
     *
     * @param uint16 the integer value to write
     * @throws IOException if an I/O error occurs while writing to the stream
     */
    private void writeUint16(int uint16) throws IOException {
        os.write((uint16 >>> 8) & 0xFF);
        os.write(uint16 & 0xFF);
    }

    /**
     * Writes an unsigned 32-bit integer to the output stream in big-endian byte
     * order.
     *
     * @param uint32 the integer value to write
     * @throws IOException if an I/O error occurs while writing to the stream
     */
    private void writeUint32(int uint32) throws IOException {
        os.write((int) ((uint32 >>> 24) & 0xFF));
        os.write((int) ((uint32 >>> 16) & 0xFF));
        os.write((int) ((uint32 >>> 8) & 0xFF));
        os.write((int) (uint32 & 0xFF));
    }

    /**
     * Writes an unsigned 64-bit integer to the output stream in big-endian byte
     * order.
     *
     * @param uint64 the integer value to write
     * @throws IOException if an I/O error occurs while writing to the stream
     */
    private void writeUint64(long uint64) throws IOException {
        os.write((int) ((uint64 >>> 56) & 0xFF));
        os.write((int) ((uint64 >>> 48) & 0xFF));
        os.write((int) ((uint64 >>> 40) & 0xFF));
        os.write((int) ((uint64 >>> 32) & 0xFF));
        os.write((int) ((uint64 >>> 24) & 0xFF));
        os.write((int) ((uint64 >>> 16) & 0xFF));
        os.write((int) ((uint64 >>> 8) & 0xFF));
        os.write((int) (uint64 & 0xFF));
    }

    /**
     * Returns the unsigned, big-endian byte representation of a non-negative
     * integer. Removes the leading sign byte if {@link BigInteger#toByteArray()}
     * includes one.
     *
     * @param value the non-negative integer
     * @return the unsigned, big-endian byte representation
     */
    private static byte[] unsignedMagnitude(BigInteger value) {
        byte[] bytes = value.toByteArray();

        if (bytes.length > 1 && bytes[0] == 0) {
            return Arrays.copyOfRange(bytes, 1, bytes.length);
        }

        return bytes;
    }
}
