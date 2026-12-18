package com.apicatalog.tree.io.gson;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertIterableEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;

import java.io.IOException;
import java.io.StringReader;
import java.math.BigDecimal;
import java.math.BigInteger;
import java.util.List;

import org.junit.jupiter.api.Test;

import com.google.gson.Gson;
import com.google.gson.GsonBuilder;
import com.google.gson.JsonParseException;
import com.google.gson.stream.JsonReader;

class LongOrBigNumberStrategyTest {

    final static Gson GSON = new GsonBuilder()
            .setObjectToNumberStrategy(LongOrBigNumberStrategy.getInstance())
            .create();

    @Test
    void testNumbers() throws IOException {

        var numbers = GSON.fromJson(GsonTest.getResource("numbers/numbers.json"), List.class);

        assertIterableEquals(List.of(
                // integers: Long if it fits, otherwise BigInteger
                new BigInteger("-9223372036854775809"),
                Long.MIN_VALUE,
                -1L,
                0L,
                0L,
                1L,
                2147483648L,
                Long.MAX_VALUE,
                new BigInteger("9223372036854775808"),
                new BigInteger("1234567890123456789012345678901234567890"),
                // a fraction: BigDecimal, keeping the scale
                new BigDecimal("-1.5"),
                new BigDecimal("-0.0"),
                new BigDecimal("0.0"),
                new BigDecimal("1.0"),
                new BigDecimal("1.10"),
                // an exponent: BigDecimal, even when the value is integral
                new BigDecimal("1e-3"),
                new BigDecimal("100e-2"),
                new BigDecimal("1e0"),
                new BigDecimal("1.5e1"),
                new BigDecimal("1e3"),
                new BigDecimal("1E3"),
                new BigDecimal("1e+3"),
                // beyond the range of double
                new BigDecimal("1e-400"),
                new BigDecimal("1e400"),
                // beyond the precision of double
                new BigDecimal("0.1000000000000000055511151231257827"),
                new BigDecimal("12345678901234567890.5")),
                numbers);
    }

    @Test
    void testScaleLimit() {
        // the scale is limited in both directions
        assertThrows(JsonParseException.class, () -> GSON.fromJson("1e10000", Object.class));
        assertThrows(JsonParseException.class, () -> GSON.fromJson("1e-10000", Object.class));
        // just below the limit
        assertEquals(new BigDecimal("1e9999"), GSON.fromJson("1e9999", Object.class));
        assertEquals(new BigDecimal("1e-9999"), GSON.fromJson("1e-9999", Object.class));
    }

    @Test
    void testLengthLimit() {
        // JsonReader reads number literals over its buffer size as strings, so
        // the limit applies to quoted values, e.g. for a Number field
        var reader = new JsonReader(new StringReader('"' + "1".repeat(10_001) + '"'));
        assertThrows(JsonParseException.class, () -> LongOrBigNumberStrategy.getInstance().readNumber(reader));
    }
}
