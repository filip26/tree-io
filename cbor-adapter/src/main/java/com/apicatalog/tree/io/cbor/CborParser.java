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

    public CborParser(InputStream stream) {
        this(stream, new ArrayDeque<>());
    }

    public CborParser(InputStream stream, Deque<NodeType> nodes) {
        this.is = stream;
        this.structures = new ArrayDeque<>();

        this.decoder = new ScalarDecoder(stream);
        this.tags = new ArrayList<>();

        this.structures.push(new Structure(null, -1));

        this.maxMapSize = -1;
        this.maxArrayLength = -1;
        this.maxNestedTags = -1;
    }

    public static CborParser newParser(InputStream is) {
        return new CborParser(is);
    }

    @Override
    public Number numberValue() {
        return (Number) scalar;
    }

    @Override
    public String stringValue() {
        return (String) scalar;
    }

    @Override
    public byte[] binaryValue() {
        return (byte[]) scalar;
    }

    @Override
    public NodeType nodeType() {
        return nodeType;
    }

    @Override
    public NodeContext context() {
        return nodeContext;
    }

    public long counter() {
        return structures.peek().counter;
    }

    @Override
    public int dimension() {
        return structures.peek().dimension;
    }

    @Override
    public void close() throws IOException {
        is.close();
    }

    @Override
    public Features features() {
        return CborAdapter.FEATURES;
    }

    public List<Long> tags() {
        return List.copyOf(tags);
    }

    public CborParser enableInfiniteMaps(boolean enable) {
        this.maxMapSize = -1;
        return this;
    }

    public CborParser enableInfiniteArrays(boolean enable) {
        this.maxArrayLength = -1;
        return this;
    }

    public CborParser maxMapSize(int limit) {
        this.maxMapSize = limit;
        return this;
    }

    public CborParser maxArrayLength(int limit) {
        this.maxArrayLength = limit;
        return this;
    }

    public CborParser maxNestedTags(int limit) {
        this.maxNestedTags = limit;
        return this;
    }

    @Override
    public Event next() {

        nodeType = null;
        scalar = null;

        tags.clear();

        return nextEvent();
    }

    public Event nextEvent() {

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

                var mapSize = decoder.dimension(symbol);

                if (maxArrayLength != -1 && (mapSize == -1 || mapSize > maxMapSize)) {
                    throw new IllegalStateException();
                }

                structures.push(new Structure(NodeType.MAP, mapSize));
                nodeType = NodeType.MAP;
                return Event.BEGIN_MAP;

            case ARRAY:

                var arrayLength = decoder.dimension(symbol);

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
                scalar = decoder.unsignedIntegerValue(symbol);
                nodeType = NodeType.NUMBER;
                structures.peek().plusOne();
                return Event.SCALAR;

            case NEGATIVE_INTEGER:
                scalar = decoder.negativeIntegerValue(symbol);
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
                    scalar = decoder.float16Value(symbol);
                    structures.peek().plusOne();
                    return Event.SCALAR;

                case IEEE_754_SINGLE_PRECISION_FLOAT:
                    nodeType = NodeType.NUMBER;
                    scalar = decoder.float32Value(symbol);
                    structures.peek().plusOne();
                    return Event.SCALAR;

                case IEEE_754_DOUBLE_PRECISION_FLOAT:
                    nodeType = NodeType.NUMBER;
                    scalar = decoder.doubleValue(symbol);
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
                        throw new IllegalArgumentException();
                    }

                    nodeType = NodeType.NUMBER;
                    scalar = symbol == CborAdapter.TAG_2
                            ? new BigInteger((byte[]) scalar)
                            : new BigInteger((byte[]) scalar).add(BigInteger.ONE).negate();

                    tags.add(symbol == CborAdapter.TAG_2 ? 2L : 3L);
                    return Event.SCALAR;
                }

                if (symbol == CborAdapter.TAG_4) {
                    tags.add(4L);
                    return parseBigDecimal();
                }

                tags.add(decoder.tag(symbol));

                return nextEvent();

            default:
                throw new IllegalArgumentException("Unsupported CBOR major type=" + majorType);
            }

        } catch (CborException e) {
            throw new IllegalArgumentException(e);
        }
    }

    // a decimal fraction (RFC 8949, Section 3.4.4).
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

        if (exponent instanceof Number e && mantisa instanceof Number m) {
            scalar = toBigDecimal(e, m);

        } else {
            throw new IllegalStateException();
        }

        if (nextEvent() != Event.END_SEQUENCE && dimension() != 2) {
            throw new IllegalArgumentException();
        }

        nodeType = NodeType.NUMBER;
        return Event.SCALAR;
    }

    private static BigDecimal toBigDecimal(Number exponent, Number mantisa) {
        return new BigDecimal(toBigInteger(mantisa), toScale(exponent));
    }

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

        Number unsignedIntegerValue(int initialByte) throws CborException {
            return getLengthAsBigInteger(initialByte).abs();
        }

        Number negativeIntegerValue(int initialByte) throws CborException {
            return getLengthAsBigInteger(initialByte).abs().add(BigInteger.ONE).negate();
        }

        int dimension(int initial) {
            try {
                return (int) getLength(initial); // TODO limit to int
            } catch (CborException e) {
                throw new IllegalArgumentException(e);
            }
        }

        long tag(int initial) {
            try {
                return getLength(initial);
            } catch (CborException e) {
                throw new IllegalArgumentException(e);
            }
        }

        float float32Value(int initialByte) throws CborException {
            int bits = 0;
            byte[] symbols = nextSymbols(4);
            bits |= symbols[0] & 0xFF;
            bits <<= 8;
            bits |= symbols[1] & 0xFF;
            bits <<= 8;
            bits |= symbols[2] & 0xFF;
            bits <<= 8;
            bits |= symbols[3] & 0xFF;
            return Float.intBitsToFloat(bits);
        }

        float float16Value(int initialByte) throws CborException {
            byte[] symbols = nextSymbols(2);
            int bits = (symbols[0] & 0xFF) << 8 | (symbols[1] & 0xFF);

            int s = (bits & 0x8000) >> 15;
            int e = (bits & 0x7C00) >> 10;
            int f = bits & 0x03FF;

            if (e == 0) {
                return (float) ((s != 0 ? -1 : 1) * Math.pow(2, -14) * (f / Math.pow(2, 10)));
            } else if (e == 0x1F) {
                return f != 0 ? Float.NaN : (s != 0 ? -1 : 1) * Float.POSITIVE_INFINITY;
            }

            return (float) ((s != 0 ? -1 : 1) * Math.pow(2, e - 15) * (1 + f / Math.pow(2, 10)));
        }

        double doubleValue(int initialByte) throws CborException {
            long bits = 0;
            byte[] symbols = nextSymbols(8);
            bits |= symbols[0] & 0xFF;
            bits <<= 8;
            bits |= symbols[1] & 0xFF;
            bits <<= 8;
            bits |= symbols[2] & 0xFF;
            bits <<= 8;
            bits |= symbols[3] & 0xFF;
            bits <<= 8;
            bits |= symbols[4] & 0xFF;
            bits <<= 8;
            bits |= symbols[5] & 0xFF;
            bits <<= 8;
            bits |= symbols[6] & 0xFF;
            bits <<= 8;
            bits |= symbols[7] & 0xFF;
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

        Number getNumber(int initialByte) throws CborException {
            switch (AdditionalInformation.ofByte(initialByte)) {
            case DIRECT:
                return initialByte & 31;
            case ONE_BYTE:
                return nextSymbol();
            case TWO_BYTES:
                int twoByteValue = 0;
                byte[] symbols = nextSymbols(2);
                twoByteValue |= (symbols[0] & 0xFF) << 8;
                twoByteValue |= (symbols[1] & 0xFF) << 0;
                return twoByteValue;
            case FOUR_BYTES:
                int fourByteValue = 0;
                symbols = nextSymbols(4);
                fourByteValue |= (symbols[0] & 0xFF) << 24;
                fourByteValue |= (symbols[1] & 0xFF) << 16;
                fourByteValue |= (symbols[2] & 0xFF) << 8;
                fourByteValue |= (symbols[3] & 0xFF) << 0;
                return fourByteValue;
            case EIGHT_BYTES:
                long eightByteValue = 0;
                symbols = nextSymbols(8);
                eightByteValue |= (long) (symbols[0] & 0xFF) << 56;
                eightByteValue |= (long) (symbols[1] & 0xFF) << 48;
                eightByteValue |= (long) (symbols[2] & 0xFF) << 40;
                eightByteValue |= (long) (symbols[3] & 0xFF) << 32;
                eightByteValue |= (long) (symbols[4] & 0xFF) << 24;
                eightByteValue |= (long) (symbols[5] & 0xFF) << 16;
                eightByteValue |= (long) (symbols[6] & 0xFF) << 8;
                eightByteValue |= (long) (symbols[7] & 0xFF) << 0;
                return eightByteValue;

            case INDEFINITE:
            case RESERVED:
            default:
                throw new CborException("Reserved additional information");
            }
        }
    }

    private static class Structure {
        final NodeType type;
        final int dimension;

        long counter;

        Structure(NodeType type, int dimension) {
            this.type = type;
            this.dimension = dimension;
            this.counter = 0;
        }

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
