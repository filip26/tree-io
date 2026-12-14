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

public class CborEmitter implements TreeEmitter, TreeProcessor, Flushable, Closeable {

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

    private static final byte ONE_BYTE = (byte) AdditionalInformation.ONE_BYTE.getValue();
    private static final byte TWO_BYTES = (byte) AdditionalInformation.TWO_BYTES.getValue();
    private static final byte FOUR_BYTES = (byte) AdditionalInformation.FOUR_BYTES.getValue();
    private static final byte EIGHT_BYTES = (byte) AdditionalInformation.EIGHT_BYTES.getValue();

    private static final byte UNICODE_STRING = (byte) (MajorType.UNICODE_STRING.getValue() << 5);
    private static final byte BYTE_STRING = (byte) (MajorType.BYTE_STRING.getValue() << 5);
    private static final byte UNSIGNED_INTEGER = (byte) (MajorType.UNSIGNED_INTEGER.getValue() << 5);
    private static final byte NEGATIVE_INTEGER = (byte) (MajorType.NEGATIVE_INTEGER.getValue() << 5);
    private static final byte TAG = (byte) (MajorType.TAG.getValue() << 5);
    private static final byte MAP = (byte) (MajorType.MAP.getValue() << 5);
    private static final byte ARRAY = (byte) (MajorType.ARRAY.getValue() << 5);

    private static final BigInteger MINUS_ONE = BigInteger.ONE.negate();

    private static final long MAX_UINT8 = BigInteger.ONE.shiftLeft(8).longValue();
    private static final long MAX_UINT16 = BigInteger.ONE.shiftLeft(16).longValue();
    private static final long MAX_UINT32 = BigInteger.ONE.shiftLeft(32).longValue();

    private final Deque<Structure> stack;
    private final OutputStream os;

    public CborEmitter(OutputStream os) {
        this.stack = new ArrayDeque<>();
        this.os = os;
    }

    @Override
    public Features features() {
        return CborAdapter.FEATURES;
    }

    @Override
    public void nullValue(NodeContext context) {
        try {
            os.write(NULL);
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    @Override
    public void booleanValue(NodeContext context, boolean value) {
        try {
            os.write(value ? TRUE : FALSE);
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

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

    @Override
    public void numberValue(NodeContext context, Number value) {
        switch (value) {
        case Short s -> numericValue(context, (long) s);
        case Integer i -> numericValue(context, (long) i);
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

    @Override
    public void numericValue(NodeContext context, BigInteger value) {
        if (value.signum() < 0) {
            negativeInteger(context, value);
            return;
        }
        // unsigned integer
        unsignedInteger(context, value);
    }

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

    public void unsignedInteger(NodeContext context, BigInteger value) {
        integralValue(context, false, value);
    }

    public void negativeInteger(NodeContext context, BigInteger value) {
        integralValue(context, true, MINUS_ONE.subtract(value).abs());
    }

    @Override
    public void numericValue(NodeContext context, BigDecimal value) {

        try {
            if (value.compareTo(BigDecimal.ZERO) == 0) {
                writeFloat16(value.floatValue());
                return;
            }

            os.write(CborAdapter.TAG_4);
            beginSequence(context, 2);
            numericValue(NodeContext.FIRST_ELEMENT, -value.scale());
            numericValue(NodeContext.ELEMENT, value.unscaledValue());
            endSequence(context);

        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    public void numericValue(NodeContext context, float value) {

        try {
            if (value == 0.0) {
                writeFloat16(value);
                return;
            }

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

    @Override
    public void numericValue(NodeContext context, double value) {
        try {
            if (value == 0.0) {
                writeFloat16((float) value);
                return;
            }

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

    @Override
    public void binaryValue(NodeContext context, byte[] bytes) {
        try {
            writeMajorType(BYTE_STRING, bytes.length);
            os.write(bytes);
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    @Override
    public void beginMap(NodeContext context, int dimension) {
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

    @Override
    public void beginSequence(NodeContext context, int dimension) {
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

    // emit a tag represented as unsigned long
    public void tag(long tag) {
        try {
            writeMajorType(TAG, tag);
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    @Override
    public void close() throws IOException {
        os.close();
    }

    @Override
    public void flush() throws IOException {
        os.flush();
    }

    private void integralValue(NodeContext context, boolean isNegative, BigInteger value) {
        try {

            var type = isNegative ? NEGATIVE_INTEGER : UNSIGNED_INTEGER;

            // uint8
            if (value.bitLength() <= 8) {

                if (value.intValue() < 24) {
                    os.write(type | value.intValue());
                    return;
                }

                os.write(type | ONE_BYTE);
                os.write(value.intValue());
                return;
            }

            // uint16
            if (value.bitLength() <= 16) {
                os.write(type | TWO_BYTES);
                writeUint16(value.intValue());
                return;
            }

            // uint32
            if (value.bitLength() <= 32) {
                os.write(type | FOUR_BYTES);
                writeUint32(value.intValue());
                return;
            }

            // uint64
            if (value.bitLength() <= 64) {
                os.write(type | EIGHT_BYTES);
                writeUint64(value);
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

    private void writeUint16(int uint16) throws IOException {
        os.write((uint16 >>> 8) & 0xFF);
        os.write(uint16 & 0xFF);
    }

    private void writeUint32(long uint32) throws IOException {
        os.write((int) ((uint32 >>> 24) & 0xFF));
        os.write((int) ((uint32 >>> 16) & 0xFF));
        os.write((int) ((uint32 >>> 8) & 0xFF));
        os.write((int) (uint32 & 0xFF));
    }

    private void writeUint64(BigInteger value) throws IOException {
        byte[] bytes = value.toByteArray();
        // BigInteger.toByteArray() uses big-endian two's complement and may include a
        // leading 0x00 sign byte
        // or fewer than 8 bytes for values < 2^56.

        int index = Math.max(0, bytes.length - 8);

        for (int i = bytes.length - index; i < 8; i++) {
            os.write(0);
        }

        os.write(bytes, index, bytes.length - index);
    }

    private void writeFloat16(float value) throws IOException {
        int bits = fromFloat(value);
        os.write((byte) ((7 << 5) | 25));
        os.write((byte) ((bits >> 8) & 0xFF));
        os.write((byte) ((bits >> 0) & 0xFF));
    }

    /**
     * @param fval the float value
     * @return all higher 16 bits as 0 for all results
     * @see <a href="http://stackoverflow.com/a/6162687">Stack Overflow</a>
     */
    private static int fromFloat(float fval) {
        int fbits = Float.floatToIntBits(fval);
        int sign = fbits >>> 16 & 0x8000; // sign only
        int val = 0x1000 + fbits & 0x7fffffff; // rounded value

        if (val >= 0x47800000) // might be or become NaN/Inf
        { // avoid Inf due to rounding
            if ((fbits & 0x7fffffff) >= 0x47800000) { // is or must become
                                                      // NaN/Inf
                if (val < 0x7f800000) {// was value but too large
                    return sign | 0x7c00; // make it +/-Inf
                }
                return sign | 0x7c00 | // remains +/-Inf or NaN
                        (fbits & 0x007fffff) >>> 13; // keep NaN (and
                                                     // Inf) bits
            }
            return sign | 0x7bff; // unrounded not quite Inf
        }
        if (val >= 0x38800000) { // remains normalized value
            return sign | val - 0x38000000 >>> 13; // exp - 127 + 15
        }
        if (val < 0x33000000) { // too small for subnormal
            return sign; // becomes +/-0
        }
        val = (fbits & 0x7fffffff) >>> 23; // tmp exp for subnormal calc
        return sign | ((fbits & 0x7fffff | 0x800000) // add subnormal bit
                + (0x800000 >>> val - 102) // round depending on cut off
                >>> 126 - val); // div by 2^(1-(exp-127+15)) and >> 13 | exp=0
    }

    private static byte[] unsignedMagnitude(BigInteger value) {
        byte[] bytes = value.toByteArray();

        if (bytes.length > 1 && bytes[0] == 0) {
            return Arrays.copyOfRange(bytes, 1, bytes.length);
        }

        return bytes;
    }

    private void writeMajorType(int type, long length) throws IOException {

        if (length < 24L) {
            os.write((byte) (type | length));
            return;
        }
        if (length < MAX_UINT8) {
            os.write(type | ONE_BYTE);
            os.write((byte) length);
            return;
        }
        if (length < MAX_UINT16) {
            os.write(type | TWO_BYTES);
            writeUint16((int) length);
            return;
        }
        if (length < MAX_UINT32) {
            os.write(type | FOUR_BYTES);
            writeUint32(length);
            return;
        }

        os.write(type | EIGHT_BYTES);
        writeUint64(BigInteger.valueOf(length));
    }
}
