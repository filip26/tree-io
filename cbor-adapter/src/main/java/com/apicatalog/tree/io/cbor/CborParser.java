package com.apicatalog.tree.io.cbor;

import java.io.Closeable;
import java.io.IOException;
import java.io.InputStream;
import java.io.UncheckedIOException;
import java.util.ArrayDeque;
import java.util.Deque;

import com.apicatalog.tree.io.Tree.Event;
import com.apicatalog.tree.io.Tree.Features;
import com.apicatalog.tree.io.Tree.NodeContext;
import com.apicatalog.tree.io.Tree.NodeType;
import com.apicatalog.tree.io.TreeParser;
import com.apicatalog.tree.io.TreeProcessor;

import co.nstant.in.cbor.CborDecoder;
import co.nstant.in.cbor.CborException;
import co.nstant.in.cbor.decoder.AbstractDecoder;
import co.nstant.in.cbor.decoder.ByteStringDecoder;
import co.nstant.in.cbor.decoder.NegativeIntegerDecoder;
import co.nstant.in.cbor.decoder.SpecialDecoder;
import co.nstant.in.cbor.decoder.TagDecoder;
import co.nstant.in.cbor.decoder.UnicodeStringDecoder;
import co.nstant.in.cbor.decoder.UnsignedIntegerDecoder;
import co.nstant.in.cbor.model.MajorType;
import co.nstant.in.cbor.model.SimpleValueType;
import co.nstant.in.cbor.model.SpecialType;

public final class CborParser implements TreeParser, TreeProcessor, Closeable {

    private final InputStream stream;
    private final Deque<Structure> structures;

    private NodeContext nodeContext;
    private NodeType nodeType;
    private Object scalar;

    private final UnsignedIntegerDecoder unsignedIntegerDecoder;
    private final NegativeIntegerDecoder negativeIntegerDecoder;
    private final ByteStringDecoder byteStringDecoder;
    private final UnicodeStringDecoder unicodeStringDecoder;
    private final TagDecoder tagDecoder;
    private final SpecialDecoder specialDecoder;

    private final Decoder decoder;

    private boolean autoDecodeRationalNumbers = true;
    private boolean autoDecodeLanguageTaggedStrings = true;

    public CborParser(InputStream stream) {
        this(stream, new ArrayDeque<NodeType>());
    }

    public CborParser(InputStream stream, Deque<NodeType> nodes) {
        this.stream = stream;
        this.structures = new ArrayDeque<Structure>();

        // TODO move to 'scalar' decoder
        this.unsignedIntegerDecoder = new UnsignedIntegerDecoder(null, stream);
        this.negativeIntegerDecoder = new NegativeIntegerDecoder(null, stream);
        this.byteStringDecoder = new ByteStringDecoder(null, stream);
        this.unicodeStringDecoder = new UnicodeStringDecoder(null, stream);
        this.tagDecoder = new TagDecoder(null, stream);
        this.specialDecoder = new SpecialDecoder(null, stream);

        this.decoder = new Decoder(null, stream);

//        nodes.push(Nod);
        this.structures.push(new Structure(null, -1L));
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

    public long dimension() {
        return structures.peek().dimension;
    }

    @Override
    public void close() throws IOException {
        stream.close();
    }

    @Override
    public Features features() {
        return CborAdapter.FEATURES;
    }

    @Override
    public Event next() {

        if (structures.peek().isComplete()) {

            var struct = structures.pop();

            nodeContext = structures.peek().context();
            structures.peek().plusOne();

            nodeType = struct.type;

            return switch (nodeType) {
            case SEQUENCE -> Event.END_SEQUENCE;
            case MAP -> Event.END_MAP;
            default -> throw new IllegalArgumentException();
            };
        }

        int symbol;

        try {
            symbol = stream.read();

        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }

        // EOF
        if (symbol == -1) {
            if (structures.peek().type != null) {
                throw new IllegalArgumentException();
            }
            if (structures.peek().isFinite() && !structures.peek().isComplete()) {
                throw new IllegalArgumentException();
            }

            nodeType = null;
            return null;
        }

        var majorType = MajorType.ofByte(symbol);
        nodeContext = structures.peek().context();

        try {
            switch (majorType) {
            case MAP:
                var dimension = decoder.dimension(symbol);

                if (dimension != -1) {
                    dimension *= 2;
                }

                structures.push(new Structure(NodeType.MAP, dimension));
                nodeType = NodeType.MAP;
                return Event.BEGIN_MAP;

            case ARRAY:
                structures.push(new Structure(NodeType.SEQUENCE, decoder.dimension(symbol)));
                nodeType = NodeType.SEQUENCE;
                return Event.BEGIN_SEQUENCE;

            case BYTE_STRING:
                scalar = byteStringDecoder.decode(symbol).getBytes();
                nodeType = NodeType.BINARY;
                structures.peek().plusOne();
                return Event.SCALAR;

            case UNICODE_STRING:
                scalar = unicodeStringDecoder.decode(symbol).getString();
                nodeType = NodeType.STRING;
                structures.peek().plusOne();
                return Event.SCALAR;

            case UNSIGNED_INTEGER:
                scalar = unsignedIntegerDecoder.decode(symbol).getValue();
                nodeType = NodeType.NUMBER;
                structures.peek().plusOne();
                return Event.SCALAR;

            case NEGATIVE_INTEGER:
                scalar = negativeIntegerDecoder.decode(symbol).getValue();
                nodeType = NodeType.NUMBER;
                structures.peek().plusOne();
                return Event.SCALAR;

            case SPECIAL:

                var special = SpecialType.ofByte(symbol);

                switch (special) {
                case BREAK:
                    if (structures.peek().dimension == -1) {
                        var struct = structures.pop();
                        structures.peek().plusOne();

                        nodeType = struct.type;

                        return switch (nodeType) {
                        case SEQUENCE -> Event.END_SEQUENCE;
                        case MAP -> Event.END_MAP;
                        default -> throw new IllegalArgumentException();
                        };
                    }
                    // TODO
                    break;

                case SIMPLE_VALUE:
                    switch (SimpleValueType.ofByte(symbol)) {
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
//                        return SimpleValue.UNDEFINED;

                    case UNALLOCATED:
//                        return new SimpleValue(initialByte & 31);

                    case RESERVED:
                    default:
                        throw new CborException("Not implemented");
                    }

                case IEEE_754_HALF_PRECISION_FLOAT:
//                    return halfPrecisionFloatDecoder.decode(initialByte);

                case IEEE_754_SINGLE_PRECISION_FLOAT:
//                    return singlePrecisionFloatDecoder.decode(initialByte);

                case IEEE_754_DOUBLE_PRECISION_FLOAT:
//                    return doublePrecisionFloatDecoder.decode(initialByte);

                case SIMPLE_VALUE_NEXT_BYTE:
//                    return new SimpleValue(nextSymbol());

                case UNALLOCATED:
                default:
                    throw new CborException("Not implemented");
                }
//                break;
//                return specialDecoder.decode(symbol);

            case TAG:
                var tag = tagDecoder.decode(symbol);

                if (autoDecodeRationalNumbers && tag.getValue() == 30) {
                    // TODO return decodeRationalNumber(next);
                } else if (autoDecodeLanguageTaggedStrings && tag.getValue() == 38) {
                    // TODO return decodeLanguageTaggedString(next);
                } else {
                    // TODO export tag and next()
                }
                break;

            case INVALID:
            default:
                throw new IllegalArgumentException("Unsupported CBOR major type " + majorType);
            }

        } catch (CborException e) {
            throw new IllegalArgumentException(e);
        }

        return null;
    }

    public long[] tags() {
        return null; // TODO
    }

    private static class Decoder extends AbstractDecoder<Object> {

        public Decoder(CborDecoder decoder, InputStream is) {
            super(decoder, is);
        }

        public long dimension(int initial) {
            try {
                return getLength(initial);
            } catch (CborException e) {
                throw new IllegalArgumentException(e);
            }
        }

        @Override
        public Object decode(int initialByte) throws CborException {
            // TODO Auto-generated method stub
            return null;
        }
    }

    private static class Structure {
        final NodeType type;
        final long dimension;

        long counter;

        Structure(NodeType type, long dimension) {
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
            return dimension == counter;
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
