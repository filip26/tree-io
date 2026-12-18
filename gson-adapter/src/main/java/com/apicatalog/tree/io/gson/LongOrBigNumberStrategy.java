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

import java.io.IOException;
import java.math.BigDecimal;
import java.math.BigInteger;

import com.google.gson.GsonBuilder;
import com.google.gson.JsonParseException;
import com.google.gson.ToNumberPolicy;
import com.google.gson.ToNumberStrategy;
import com.google.gson.stream.JsonReader;

/**
 * A {@link ToNumberStrategy} reading JSON numbers exactly:
 * <ul>
 * <li>an integer (no fraction or exponent) as a {@link Long} if it fits,
 * otherwise as a {@link BigInteger},</li>
 * <li>any other number as a {@link BigDecimal}.</li>
 * </ul>
 * <p>
 * Register it with {@link GsonBuilder#setObjectToNumberStrategy} and pass the
 * resulting {@link com.google.gson.Gson} instance to {@link GsonParser}:
 * </p>
 *
 * <pre>{@code
 * Gson gson = new GsonBuilder()
 *         .setObjectToNumberStrategy(LongOrBigNumberStrategy.getInstance())
 *         .create();
 * }</pre>
 * <p>
 * As with {@link ToNumberPolicy#BIG_DECIMAL}, numbers longer than 10,000
 * characters or with a scale of 10,000 or more are rejected, to avoid
 * performance problems with extremely large numbers.
 * </p>
 */
public final class LongOrBigNumberStrategy implements ToNumberStrategy {

    /** The shared instance; the strategy is stateless. */
    private static final LongOrBigNumberStrategy INSTANCE = new LongOrBigNumberStrategy();

    // the limits applied by Gson to BigDecimal and BigInteger values
    private static final int MAX_LENGTH = 10_000;
    private static final int MAX_SCALE = 10_000;

    private LongOrBigNumberStrategy() {
        // protected
    }

    /**
     * Returns the shared stateless instance of this strategy.
     *
     * @return the shared {@link LongOrBigNumberStrategy} instance
     */
    public static final LongOrBigNumberStrategy getInstance() {
        return INSTANCE;
    }

    @Override
    public Number readNumber(JsonReader in) throws IOException {
        final String value = in.nextString();
        try {
            return parse(value);
        } catch (NumberFormatException e) {
            throw new JsonParseException("Cannot parse " + value + "; at path " + in.getPreviousPath(), e);
        }
    }

    private static Number parse(String value) {

        if (value.length() > MAX_LENGTH) {
            throw new NumberFormatException("Number string too large: " + value.substring(0, 30) + "...");
        }

        if (isIntegral(value)) {
            final BigInteger integer = new BigInteger(value);
            return integer.bitLength() < Long.SIZE
                    ? (Number) integer.longValue()
                    : integer;
        }

        final BigDecimal decimal = new BigDecimal(value);

        // cast to long as abs(Integer.MIN_VALUE) is negative
        if (Math.abs((long) decimal.scale()) >= MAX_SCALE) {
            throw new NumberFormatException("Number has unsupported scale: " + value);
        }
        return decimal;
    }

    /**
     * Returns {@code true} if the number has neither a fraction nor an exponent, as
     * JSON grammar defines an integer.
     */
    private static boolean isIntegral(String value) {
        return value.indexOf('.') < 0 && value.indexOf('e') < 0 && value.indexOf('E') < 0;
    }
}
