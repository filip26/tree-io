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
import java.io.IOException;
import java.io.InputStream;
import java.io.UncheckedIOException;
import java.math.BigDecimal;
import java.math.BigInteger;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Deque;
import java.util.List;

import com.apicatalog.tree.io.Tree.Event;
import com.apicatalog.tree.io.Tree.Features;
import com.apicatalog.tree.io.Tree.NodeContext;
import com.apicatalog.tree.io.Tree.NodeType;
import com.apicatalog.tree.io.TreeParser;
import com.apicatalog.tree.io.TreeProcessor;

import co.nstant.in.cbor.CborException;
import co.nstant.in.cbor.decoder.AbstractDecoder;
import co.nstant.in.cbor.decoder.ByteStringDecoder;
import co.nstant.in.cbor.decoder.UnicodeStringDecoder;
import co.nstant.in.cbor.model.AdditionalInformation;
import co.nstant.in.cbor.model.MajorType;
import co.nstant.in.cbor.model.SimpleValueType;
import co.nstant.in.cbor.model.SpecialType;

/**
 * Pull-based parser that reads Concise Binary Object Representation (CBOR) data
 * from an {@link InputStream} and exposes it as a stream of tree events.
 */
public final class CborParser implements TreeParser, TreeProcessor, Closeable {

    private final InputStream is;
    private final Deque<Structure> structures;

    private final ScalarDecoder decoder;

    private NodeContext nodeContext;
    private NodeType nodeType;
    private Object scalar;
    private final List<Long> tags;

    // limits
    private int maxMapSize;
    private int maxArrayLength;
    private int maxNestedTags;

    /**
     * Creates a new CBOR parser for the specified input stream with no size or
     * nesting limits.
     *
     * @param stream the input stream containing CBOR-encoded data
     */
    public CborParser(InputStream stream) {
        this.is = stream;
        this.structures = new ArrayDeque<>();

        this.decoder = new ScalarDecoder(stream);
        this.tags = new ArrayList<>();

        this.structures.push(new Structure(null, -1));

        this.maxMapSize = -1;
        this.maxArrayLength = -1;
        this.maxNestedTags = -1;
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public Number numberValue() {
        return (Number) scalar;
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public String stringValue() {
        return (String) scalar;
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public byte[] binaryValue() {
        return (byte[]) scalar;
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public NodeType nodeType() {
        return nodeType;
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public NodeContext context() {
        return nodeContext;
    }

    /**
     * Returns the number of elements or entries processed so far in the current
     * enclosing structure.
     *
     * @return the element or entry counter for the active structure
     */
    public long counter() {
        return structures.peek().counter;
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public long dimension() {
        return structures.peek().dimension;
    }

    /**
     * Closes the underlying {@link InputStream}.
     *
     * @throws IOException if an I/O error occurs while closing the stream
     */
    @Override
    public void close() throws IOException {
        is.close();
    }

    /**
     * {@inheritDoc}
     */
    @Override
    public Features features() {
        return CborAdapter.FEATURES;
    }

    /**
     * Returns an unmodifiable snapshot of the semantic tags attached to the current
     * data item.
     *
     * @return an immutable list of CBOR tag numbers
     */
    public List<Long> tags() {
        return List.copyOf(tags);
    }

    /**
     * Clears any configured map size limit so indefinite or arbitrary-sized maps
     * are allowed.
     *
     * @return this parser instance
     */
    public CborParser enableInfiniteMaps() {
        this.maxMapSize = -1;
        return this;
    }

    /**
     * Clears any configured array length limit so indefinite or arbitrary-length
     * arrays are allowed.
     *
     * @return this parser instance
     */
    public CborParser enableInfiniteArrays() {
        this.maxArrayLength = -1;
        return this;
    }

    /**
     * Sets the maximum allowed entry count for CBOR maps, or {@code -1} for no
     * limit.
     *
     * @param limit the maximum map size, or {@code -1} to disable the limit
     * @return this parser instance
     */
    public CborParser maxMapSize(int limit) {
        this.maxMapSize = limit;
        return this;
    }

    /**
     * Sets the maximum allowed element count for CBOR arrays, or {@code -1} for no
     * limit.
     *
     * @param limit the maximum array length, or {@code -1} to disable the limit
     * @return this parser instance
     */
    public CborParser maxArrayLength(int limit) {
        this.maxArrayLength = limit;
        return this;
    }

    /**
     * Sets the maximum number of nested CBOR tags allowed on a single item, or
     * {@code -1} for no limit.
     *
     * @param limit the maximum nested tag count, or {@code -1} to disable the limit
     * @return this parser instance
     */
    public CborParser maxNestedTags(int limit) {
        this.maxNestedTags = limit;
        return this;
    }

    /**
     * Advances to and returns the next {@link Event} from the CBOR stream, or
     * {@code null} when the root stream ends.
     *
     * @return the next tree event, or {@code null} at end of stream
     * @throws UncheckedIOException     if an I/O error occurs while reading from
     *                                  the stream
     * @throws IllegalArgumentException if malformed or unsupported CBOR data is
     *                                  encountered
     * @throws IllegalStateException    if a configured size or tag limit is
     *                                  exceeded
     */
    @Override
    public Event next() {

        nodeType = null;
        scalar = null;

        tags.clear();

        return nextEvent();
    }

    /**
     * Parses the next CBOR data item and converts it into a tree event. Uses the
     * structure stack to track nested maps and arrays and emits their end events
     * when their declared dimensions are reached or an indefinite-length
     * container's break marker is encountered.
     *
     * @return the next tree event, or {@code null} when the root stream ends
     * @throws UncheckedIOException     if an I/O error occurs while reading from
     *                                  the stream
     * @throws IllegalArgumentException if malformed or unsupported CBOR data is
     *                                  encountered
     * @throws IllegalStateException    if a configured size or tag limit is
     *                                  exceeded
     */
    private Event nextEvent() {

        // Fire end events for map and sequence when completed
        if (structures.peek().isFinite() && structures.peek().isComplete()) {

            nodeType = structures.pop().type;
            nodeContext = structures.peek().context();

            structures.peek().plusOne();

            return switch (nodeType) {
            case SEQUENCE -> Event.END_SEQUENCE;
            case MAP -> Event.END_MAP;
            default -> throw new IllegalArgumentException();
            };
        }

        int symbol;

        try {
            symbol = is.read();

        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }

        // EOF
        if (symbol == -1) {
            if (structures.peek().type != null) {
                throw new IllegalArgumentException("TODO: " + structures.toString());
            }
            if (structures.peek().isFinite() && !structures.peek().isComplete()) {
                throw new IllegalArgumentException("TODO: " + structures.peek().toString());
            }

            return null;
        }

        var majorType = MajorType.ofByte(symbol);
        nodeContext = structures.peek().context();

        try {
            switch (majorType) {
            case MAP:

                var mapSize = decoder.longValue(symbol);

                if (maxArrayLength != -1 && (mapSize == -1 || mapSize > maxMapSize)) {
                    throw new IllegalStateException();
                }

                structures.push(new Structure(NodeType.MAP, mapSize));
                nodeType = NodeType.MAP;
                return Event.BEGIN_MAP;

            case ARRAY:

                var arrayLength = decoder.longValue(symbol);

                if (maxArrayLength != -1 && (arrayLength == -1 || arrayLength > maxArrayLength)) {
                    throw new IllegalStateException();
                }

                structures.push(new Structure(NodeType.SEQUENCE, arrayLength));
                nodeType = NodeType.SEQUENCE;
                return Event.BEGIN_SEQUENCE;

            case BYTE_STRING:
                scalar = decoder.binaryValue(symbol);
                nodeType = NodeType.BINARY;
                structures.peek().plusOne();
                return Event.SCALAR;

            case UNICODE_STRING:
                scalar = decoder.stringValue(symbol);
                nodeType = NodeType.STRING;
                structures.peek().plusOne();
                return Event.SCALAR;

            case UNSIGNED_INTEGER:
                scalar = decoder.numberValue(symbol, false);
                nodeType = NodeType.NUMBER;
                structures.peek().plusOne();
                return Event.SCALAR;

            case NEGATIVE_INTEGER:
                scalar = decoder.numberValue(symbol, true);
                nodeType = NodeType.NUMBER;
                structures.peek().plusOne();
                return Event.SCALAR;

            case SPECIAL:

                var special = SpecialType.ofByte(symbol);

                switch (special) {
                case BREAK:
                    // Fire end events for map and sequence when dimension is unknown
                    if (!structures.peek().isFinite()) {
                        nodeType = structures.pop().type;
                        nodeContext = structures.peek().context();

                        structures.peek().plusOne();

                        return switch (nodeType) {
                        case SEQUENCE -> Event.END_SEQUENCE;
                        case MAP -> Event.END_MAP;
                        default -> throw new IllegalArgumentException();
                        };
                    }
                    throw new IllegalArgumentException(
                            "Unexpected CBOR special type=" + special + ", major type=" + majorType);

                case SIMPLE_VALUE:
                case SIMPLE_VALUE_NEXT_BYTE:

                    var simpleValueType = SimpleValueType.ofByte(
                            special == SpecialType.SIMPLE_VALUE
                                    ? symbol
                                    : decoder.nextSymbol());

                    switch (simpleValueType) {
                    case FALSE:
                        nodeType = NodeType.FALSE;
                        structures.peek().plusOne();
                        return Event.SCALAR;

                    case TRUE:
                        nodeType = NodeType.TRUE;
                        structures.peek().plusOne();
                        return Event.SCALAR;

                    case NULL:
                        nodeType = NodeType.NULL;
                        structures.peek().plusOne();
                        return Event.SCALAR;

                    default:
                        throw new IllegalArgumentException(
                                "Unsupported CBOR simple value type=" + simpleValueType + ", major type=" + majorType);
                    }

                case IEEE_754_HALF_PRECISION_FLOAT:
                    nodeType = NodeType.NUMBER;
                    scalar = decoder.float16Value();
                    structures.peek().plusOne();
                    return Event.SCALAR;

                case IEEE_754_SINGLE_PRECISION_FLOAT:
                    nodeType = NodeType.NUMBER;
                    scalar = decoder.float32Value();
                    structures.peek().plusOne();
                    return Event.SCALAR;

                case IEEE_754_DOUBLE_PRECISION_FLOAT:
                    nodeType = NodeType.NUMBER;
                    scalar = decoder.doubleValue();
                    structures.peek().plusOne();
                    return Event.SCALAR;

                default:
                    throw new IllegalArgumentException(
                            "Unsupported CBOR special type=" + special + ", major type=" + majorType);
                }

            case TAG:

                if (maxNestedTags != -1 && tags.size() == maxNestedTags) {
                    throw new IllegalStateException();
                }

                if (symbol == CborAdapter.TAG_2 || symbol == CborAdapter.TAG_3) {

                    if (nextEvent() != Event.SCALAR) {
                        throw new IllegalArgumentException();
                    }

                    if (nodeType != NodeType.BINARY) {
                        throw new IllegalArgumentException("Expected byte string but got " + nodeType);
                    }

                    nodeType = NodeType.NUMBER;
                    scalar = symbol == CborAdapter.TAG_2
                            ? new BigInteger(1, (byte[]) scalar)
                            : new BigInteger(1, (byte[]) scalar).add(BigInteger.ONE).negate();

                    return Event.SCALAR;
                }

                if (symbol == CborAdapter.TAG_4) {
                    return parseBigDecimal();
                }

                tags.add(decoder.longValue(symbol));

                return nextEvent();

            default:
                throw new IllegalArgumentException("Unsupported CBOR major type=" + majorType);
            }

        } catch (CborException e) {
            throw new IllegalArgumentException(e);
        }
    }

    /**
     * Parses a CBOR decimal fraction (tag 4) represented by a two-element array
     * containing its exponent and mantissa.
     *
     * @return {@link Event#SCALAR} containing the parsed {@link BigDecimal}
     * @throws IllegalArgumentException if the tagged value does not contain the
     *                                  expected array or numeric components
     */
    private Event parseBigDecimal() {

        if (nextEvent() != Event.BEGIN_SEQUENCE && dimension() != 2) {
            throw new IllegalArgumentException();
        }

        if (nextEvent() != Event.SCALAR) {
            throw new IllegalArgumentException();
        }
        var exponent = scalar;

        if (nextEvent() != Event.SCALAR) {
            throw new IllegalArgumentException();
        }
        var mantisa = scalar;

        if (nextEvent() != Event.END_SEQUENCE && dimension() != 2) {
            throw new IllegalArgumentException();
        }

        if (exponent instanceof Number e && mantisa instanceof Number m) {
            scalar = toBigDecimal(e, m);
            nodeType = NodeType.NUMBER;
            return Event.SCALAR;
        }

        throw new IllegalArgumentException();
    }

    /**
     * Constructs a decimal value from its exponent and mantissa.
     *
     * @param exponent the decimal exponent
     * @param mantissa the unscaled integer value
     * @return the decimal value represented by the exponent and mantissa
     * @throws IllegalArgumentException if either component has an unsupported type
     */
    private static BigDecimal toBigDecimal(Number exponent, Number mantisa) {
        return new BigDecimal(toBigInteger(mantisa), toScale(exponent));
    }

    /**
     * Converts a CBOR decimal fraction exponent to a {@link BigDecimal} scale by
     * negating its value.
     *
     * @param exponent the decimal fraction exponent
     * @return the corresponding decimal scale
     * @throws ArithmeticException      if the exponent cannot be represented as an
     *                                  {@code int}
     * @throws IllegalArgumentException if the exponent has an unsupported type
     */
    private static int toScale(Number exponent) {
        return Math.toIntExact(
                Math.negateExact(
                        switch (exponent) {
                        case Integer i -> i.longValue();
                        case Long l -> l;
                        case BigInteger bi -> bi.longValueExact();
                        default -> throw new IllegalArgumentException("Unsupported exponent type: " + exponent);
                        }));
    }

    /**
     * Converts a supported integral number to a {@link BigInteger}.
     *
     * @param value the integral number to convert
     * @return the corresponding {@link BigInteger}
     * @throws IllegalArgumentException if the value has an unsupported type
     */
    private static BigInteger toBigInteger(Number value) {
        return switch (value) {
        case Integer i -> BigInteger.valueOf(i.longValue());
        case Long l -> BigInteger.valueOf(l);
        case BigInteger bi -> bi;
        default -> throw new IllegalArgumentException("Unsupported mantissa type: " + value);
        };
    }

    private static class ScalarDecoder extends AbstractDecoder<Object> {

        private final ByteStringDecoder byteStringDecoder;
        private final UnicodeStringDecoder unicodeStringDecoder;

        ScalarDecoder(InputStream is) {
            super(null, is);
            this.byteStringDecoder = new ByteStringDecoder(null, is);
            this.unicodeStringDecoder = new UnicodeStringDecoder(null, is);
        }

        String stringValue(int symbol) throws CborException {
            return unicodeStringDecoder.decode(symbol).getString();
        }

        byte[] binaryValue(int symbol) throws CborException {
            return byteStringDecoder.decode(symbol).getBytes();
        }

        long longValue(int initial) {
            try {
                return getLength(initial);
            } catch (CborException e) {
                throw new IllegalArgumentException(e);
            }
        }

        float float32Value() throws CborException {
            byte[] s = nextSymbols(4);
            int bits = ((s[0] & 0xFF) << 24)
                    | ((s[1] & 0xFF) << 16)
                    | ((s[2] & 0xFF) << 8)
                    | (s[3] & 0xFF);
            return Float.intBitsToFloat(bits);
        }

        float float16Value() throws CborException {
            byte[] symbols = nextSymbols(2);
            short bits = (short) (((symbols[0] & 0xFF) << 8) | (symbols[1] & 0xFF));
            return Float.float16ToFloat(bits);
        }

        double doubleValue() throws CborException {
            byte[] s = nextSymbols(8);
            long bits = ((s[0] & 0xFFL) << 56)
                    | ((s[1] & 0xFFL) << 48)
                    | ((s[2] & 0xFFL) << 40)
                    | ((s[3] & 0xFFL) << 32)
                    | ((s[4] & 0xFFL) << 24)
                    | ((s[5] & 0xFFL) << 16)
                    | ((s[6] & 0xFFL) << 8)
                    | (s[7] & 0xFFL);
            return Double.longBitsToDouble(bits);
        }

        @Override
        public Object decode(int initialByte) throws CborException {
            throw new UnsupportedOperationException();
        }

        @Override
        public int nextSymbol() throws CborException {
            return super.nextSymbol();
        }

        Number numberValue(int initialByte, boolean isNegative) throws CborException {
            return switch (AdditionalInformation.ofByte(initialByte)) {

            case DIRECT -> {
                int uint4 = initialByte & 0x1F;
                yield isNegative ? -uint4 - 1 : uint4;
            }

            case ONE_BYTE -> {
                int uint8 = nextSymbol() & 0xFF;
                yield isNegative ? -uint8 - 1 : uint8;
            }

            case TWO_BYTES -> {
                byte[] symbols = nextSymbols(2);

                int uint16 = ((symbols[0] & 0xFF) << 8)
                        | (symbols[1] & 0xFF);

                yield isNegative ? -uint16 - 1 : uint16;
            }

            case FOUR_BYTES -> {
                byte[] symbols = nextSymbols(4);

                long uint32 = ((symbols[0] & 0xFFL) << 24)
                        | ((symbols[1] & 0xFFL) << 16)
                        | ((symbols[2] & 0xFFL) << 8)
                        | (symbols[3] & 0xFFL);

                if (uint32 == 0) {
                    yield isNegative ? -1 : 0;
                }

                if (isNegative) {
                    uint32 = -uint32 - 1;

                    if (uint32 >= Integer.MIN_VALUE) {
                        yield (int) uint32;
                    }

                } else if (uint32 <= Integer.MAX_VALUE) {
                    yield (int) uint32;
                }

                yield uint32;
            }

            case EIGHT_BYTES -> {
                byte[] symbols = nextSymbols(8);

                long uint64 = ((symbols[0] & 0xFFL) << 56)
                        | ((symbols[1] & 0xFFL) << 48)
                        | ((symbols[2] & 0xFFL) << 40)
                        | ((symbols[3] & 0xFFL) << 32)
                        | ((symbols[4] & 0xFFL) << 24)
                        | ((symbols[5] & 0xFFL) << 16)
                        | ((symbols[6] & 0xFFL) << 8)
                        | (symbols[7] & 0xFFL);

                if (uint64 == 0) {
                    yield isNegative ? -1 : 0;
                }

                if (uint64 > 0) {
                    yield isNegative ? -uint64 - 1 : uint64;
                }

                var bigInteger = new BigInteger(Long.toUnsignedString(uint64));
                yield isNegative ? bigInteger.negate().subtract(BigInteger.ONE) : bigInteger;
            }

            case INDEFINITE -> throw new CborException("Reserved additional information");
            default -> throw new CborException("Reserved additional information");

            };
        }
    }

    /**
     * Tracks the type, declared dimension, and number of processed items in a CBOR
     * map or array.
     */
    private static class Structure {
        final NodeType type;
        final long dimension;

        long counter;

        Structure(NodeType type, long dimension) {
            this.type = type;
            this.dimension = dimension;
            this.counter = 0;
        }

        /**
         * Increments the number of processed nodes in this structure.
         *
         * @throws IllegalStateException if the structure is already complete
         */
        void plusOne() {
            if (isComplete()) {
                throw new IllegalStateException();
            }
            this.counter++;
        }

        boolean isFinite() {
            return dimension != -1l;
        }

        boolean isComplete() {
            return (type == NodeType.MAP ? (2 * dimension) : dimension) == counter;
        }

        NodeContext context() {
            return switch (type) {
            case MAP -> counter == 0
                    ? NodeContext.FIRST_ENTRY_KEY
                    : counter % 2 == 0
                            ? NodeContext.ENTRY_KEY
                            : NodeContext.ENTRY_VALUE;

            case SEQUENCE -> counter == 0
                    ? NodeContext.FIRST_ELEMENT
                    : NodeContext.ELEMENT;

            case null -> NodeContext.ROOT;
            default -> throw new IllegalArgumentException();
            };
        }

        @Override
        public String toString() {
            return "Structure[" + type + ", dimension=" + dimension + ", counter=" + counter + "]";
        }
    }
}
