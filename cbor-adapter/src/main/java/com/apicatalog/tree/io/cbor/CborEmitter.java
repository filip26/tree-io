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
import java.util.HexFormat;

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

    private static final byte UNICODE_STRING = (byte) (MajorType.UNICODE_STRING.getValue() << 5);
    private static final byte BYTE_STRING = (byte) (MajorType.BYTE_STRING.getValue() << 5);
    private static final byte UNSIGNED_INTEGER = (byte) (MajorType.UNSIGNED_INTEGER.getValue() << 5);
    private static final byte NEGATIVE_INTEGER = (byte) (MajorType.NEGATIVE_INTEGER.getValue() << 5);
    private static final byte TAG = (byte) (MajorType.TAG.getValue() << 5);
    private static final byte MAP = (byte) (MajorType.MAP.getValue() << 5);
    private static final byte ARRAY = (byte) (MajorType.ARRAY.getValue() << 5);
    private static final byte SPECIAL = (byte) (MajorType.SPECIAL.getValue() << 5);

    private static final BigInteger MINUS_ONE = BigInteger.ONE.negate();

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

    @Override
    public void numericValue(NodeContext context, BigInteger value) {
        if (value.signum() < 0) {
            // negative unsigned integer
            bigInteger(context, true, MINUS_ONE.subtract(value).abs());
            return;
        }
        // unsigned integer
        bigInteger(context, false, value);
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

    private void writeUint16(int uint16) throws IOException {
        os.write((uint16 >>> 8) & 0xFF);
        os.write(uint16 & 0xFF);
    }

    private void writeUint32(int uint32) throws IOException {
        os.write((int) ((uint32 >>> 24) & 0xFF));
        os.write((int) ((uint32 >>> 16) & 0xFF));
        os.write((int) ((uint32 >>> 8) & 0xFF));
        os.write((int) (uint32 & 0xFF));
    }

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

    private void writeFloat16(float value) throws IOException {
        int bits = Short.toUnsignedInt(Float.floatToFloat16(value));
        os.write(CborAdapter.IEEE_754_HALF_PRECISION_FLOAT);
        os.write((bits >> 8) & 0xFF);
        os.write(bits & 0xFF);
    }

    private static byte[] unsignedMagnitude(BigInteger value) {
        byte[] bytes = value.toByteArray();

        if (bytes.length > 1 && bytes[0] == 0) {
            return Arrays.copyOfRange(bytes, 1, bytes.length);
        }

        return bytes;
    }
}
