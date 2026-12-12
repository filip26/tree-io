package com.apicatalog.tree.io.cbor;

import java.io.Closeable;
import java.io.IOException;
import java.io.InputStream;
import java.io.UncheckedIOException;
import java.math.BigDecimal;
import java.math.BigInteger;
import java.util.ArrayDeque;
import java.util.Deque;

import com.apicatalog.tree.io.Tree.Event;
import com.apicatalog.tree.io.Tree.Features;
import com.apicatalog.tree.io.Tree.NodeContext;
import com.apicatalog.tree.io.Tree.NodeType;
import com.apicatalog.tree.io.TreeParser;
import com.apicatalog.tree.io.TreeProcessor;

import co.nstant.in.cbor.CborException;
import co.nstant.in.cbor.decoder.AbstractDecoder;
import co.nstant.in.cbor.decoder.ByteStringDecoder;
import co.nstant.in.cbor.decoder.SinglePrecisionFloatDecoder;
import co.nstant.in.cbor.decoder.SpecialDecoder;
import co.nstant.in.cbor.decoder.TagDecoder;
import co.nstant.in.cbor.decoder.UnicodeStringDecoder;
import co.nstant.in.cbor.model.AdditionalInformation;
import co.nstant.in.cbor.model.MajorType;
import co.nstant.in.cbor.model.SimpleValueType;
import co.nstant.in.cbor.model.SinglePrecisionFloat;
import co.nstant.in.cbor.model.SpecialType;

public final class CborParser implements TreeParser, TreeProcessor, Closeable {

    private final InputStream is;
    private final Deque<Structure> structures;

    private final ScalarDecoder decoder;
    private final TagDecoder tagDecoder;

    private NodeContext nodeContext;
    private NodeType nodeType;
    private Object scalar;

    private boolean autoDecodeRationalNumbers = true;
    private boolean autoDecodeLanguageTaggedStrings = true;

    public CborParser(InputStream stream) {
        this(stream, new ArrayDeque<NodeType>());
    }

    public CborParser(InputStream stream, Deque<NodeType> nodes) {
        this.is = stream;
        this.structures = new ArrayDeque<Structure>();

        this.decoder = new ScalarDecoder(stream);
        this.tagDecoder = new TagDecoder(null, is);
        ;

        this.structures.push(new Structure(null, -1));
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

    public long[] tags() {
        return null; // TODO
    }

    @Override
    public Event next() {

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

            nodeType = null;
            return null;
        }

        var majorType = MajorType.ofByte(symbol);
        nodeContext = structures.peek().context();

        try {
            switch (majorType) {
            case MAP:
                structures.push(new Structure(NodeType.MAP, decoder.dimension(symbol)));
                nodeType = NodeType.MAP;
                return Event.BEGIN_MAP;

            case ARRAY:
                structures.push(new Structure(NodeType.SEQUENCE, decoder.dimension(symbol)));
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
                    var simpleValueType = SimpleValueType.ofByte(symbol);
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

                    case UNDEFINED:
                    case UNALLOCATED:
                    case RESERVED:
                    default:
                        throw new IllegalArgumentException(
                                "Unsupported CBOR simple value type=" + simpleValueType + ", major type=" + majorType);
                    }

                case IEEE_754_HALF_PRECISION_FLOAT:
                    nodeType = NodeType.NUMBER;
                    scalar = decoder.halfPrecisionValue(symbol);
                    structures.peek().plusOne();
                    return Event.SCALAR;

                case IEEE_754_SINGLE_PRECISION_FLOAT:
                    nodeType = NodeType.NUMBER;
                    scalar = decoder.floatValue(symbol);
                    structures.peek().plusOne();
                    return Event.SCALAR;

//                case IEEE_754_DOUBLE_PRECISION_FLOAT:
//                    return doublePrecisionFloatDecoder.decode(initialByte);

//                case SIMPLE_VALUE_NEXT_BYTE:
//                    return new SimpleValue(nextSymbol());

//                case UNALLOCATED:
                default:
                    throw new IllegalArgumentException(
                            "Unsupported CBOR special type=" + special + ", major type=" + majorType);
                }
//                break;
//                return specialDecoder.decode(symbol);

            case TAG:

                var tag = tagDecoder.decode(symbol);

//                System.out.println(tag + ", " + tag.getValue());
                if (tag.getValue() == 2) {

                    if (next() != Event.SCALAR) {
                        throw new IllegalArgumentException();
                    }

                    if (nodeType != NodeType.BINARY) {
                        throw new IllegalArgumentException();
                    }

                    nodeType = NodeType.NUMBER;
                    scalar = new BigInteger((byte[]) scalar);
                    System.out.println("< " + scalar);
//                    structures.peek().plusOne();
                    return Event.SCALAR;
                }

                if (tag.getValue() == 3) {

                    if (next() != Event.SCALAR) {
                        throw new IllegalArgumentException();
                    }

                    if (nodeType != NodeType.BINARY) {
                        throw new IllegalArgumentException();
                    }

                    nodeType = NodeType.NUMBER;
                    scalar = new BigInteger((byte[]) scalar).add(BigInteger.ONE).negate();
//                    structures.peek().plusOne();
                    return Event.SCALAR;
                }

                if (tag.getValue() == 4) {
                    return parseBigDecimal();
                }

                if (autoDecodeRationalNumbers && tag.getValue() == 30) {
//                    // TODO return decodeRationalNumber(next);
//                    nodeType = NodeType.FALSE;
//                    structures.peek().plusOne();
//                    return Event.SCALAR;

                } else if (autoDecodeLanguageTaggedStrings && tag.getValue() == 38) {
                    // TODO return decodeLanguageTaggedString(next);
                } else {
                    // TODO export tag and next()
                }

            case INVALID:
            default:
                throw new IllegalArgumentException("Unsupported CBOR major type=" + majorType);
            }

        } catch (CborException e) {
            throw new IllegalArgumentException(e);
        }
    }

    // a decimal fraction (RFC 8949, Section 3.4.4).
    Event parseBigDecimal() {
        var e = next();
        if (e != Event.BEGIN_SEQUENCE && dimension() != 2) {
            throw new IllegalArgumentException("> " + e + ", " + nodeType + ", " + scalar);
        }

        next();
        var exponent = scalar;
        next();

        var mantisa = scalar;

        scalar = toBigDecimal(exponent, mantisa);

        if (next() != Event.END_SEQUENCE && dimension() != 2) {
            throw new IllegalArgumentException();
        }

        nodeType = NodeType.NUMBER;
//        structures.peek().plusOne();
        return Event.SCALAR;
    }

    public static BigDecimal toBigDecimal(Object exponent, Object mantisa) {
        int scale = toScale(exponent);
        BigInteger unscaled = toBigInteger(mantisa);
        return new BigDecimal(unscaled, scale);
    }

    private static int toScale(Object exponent) {
        long exp = switch (exponent) {
        case Integer i -> i.longValue();
        case Long l -> l;
        case BigInteger bi -> bi.longValueExact();
        default -> throw new IllegalArgumentException("Unsupported exponent type: " + exponent);
        };
        long negated = Math.negateExact(exp);
        return Math.toIntExact(negated);
    }

    private static BigInteger toBigInteger(Object value) {
        return switch (value) {
        case Integer i -> BigInteger.valueOf(i.longValue());
        case Long l -> BigInteger.valueOf(l);
        case BigInteger bi -> bi;
        default -> throw new IllegalArgumentException("Unsupported mantissa type: " + value);
        };
    }

    private static class ScalarDecoder extends AbstractDecoder<Object> {

        private static final BigInteger MINUS_ONE = BigInteger.valueOf(-1);

        private final ByteStringDecoder byteStringDecoder;
        private final UnicodeStringDecoder unicodeStringDecoder;
        private final SpecialDecoder specialDecoder;

        public ScalarDecoder(InputStream is) {
            super(null, is);
            this.byteStringDecoder = new ByteStringDecoder(null, is);
            this.unicodeStringDecoder = new UnicodeStringDecoder(null, is);
            this.specialDecoder = new SpecialDecoder(null, is);
        }

        public String stringValue(int symbol) throws CborException {
            return unicodeStringDecoder.decode(symbol).getString();
        }

        public byte[] binaryValue(int symbol) throws CborException {
            return byteStringDecoder.decode(symbol).getBytes();
        }

        public Number unsignedIntegerValue(int initialByte) throws CborException {
            return getLengthAsBigInteger(initialByte).abs();
        }

        public Number negativeIntegerValue(int initialByte) throws CborException {
            return getLengthAsBigInteger(initialByte).abs().add(BigInteger.ONE).negate();
        }

        public int dimension(int initial) {
            try {
                return (int) getLength(initial); // TODO limit to int
            } catch (CborException e) {
                throw new IllegalArgumentException(e);
            }
        }

        public float floatValue(int initialByte) throws CborException {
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

        public float halfPrecisionValue(int initialByte) throws CborException {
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

        @Override
        public Object decode(int initialByte) throws CborException {
            throw new UnsupportedOperationException();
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
