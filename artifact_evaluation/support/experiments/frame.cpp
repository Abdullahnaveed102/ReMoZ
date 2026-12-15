// ReMoZ | BOL1 and SZp continuous-transfer frame test
//
// stdin: one input frame followed by the expected output, little-endian.
// stdout: the number of clocks from configuration acceptance to result.
// The encoder emits bytes; the decoder emits binary32 words.
#include "Vframe.h"
#include <algorithm>
#include <cstdint>
#include <iostream>
#include <stdexcept>
#include <string>
#include <vector>

using Bytes = std::vector<uint8_t>;
constexpr unsigned samples = 4096;
#ifdef BOL1
constexpr unsigned lanes = 1;
#else
constexpr unsigned lanes = 4;
#endif

static Bytes read_bytes(unsigned count) {
    Bytes data(count);
    if (!std::cin.read(reinterpret_cast<char *>(data.data()), count))
        throw std::runtime_error("short frame");
    return data;
}

static uint32_t unpack(const Bytes &data, unsigned start, unsigned size) {
    uint32_t value = 0;
    for (unsigned i = 0; i < size; ++i)
        value |= uint32_t(data.at(start + i)) << (i * 8);
    return value;
}

static void tick(Vframe &dut) {
    dut.clock = 0;
    dut.eval();
    dut.clock = 1;
    dut.eval();
    dut.clock = 0;
    dut.eval();
}

static unsigned run(Vframe &dut, unsigned encoded_size, uint32_t bound) {
#ifdef ENCODE
    constexpr unsigned in_width = 4;
    const unsigned input_count = samples;
    const unsigned output_count = encoded_size;
    const unsigned output_bytes = encoded_size;
    const Bytes input = read_bytes(samples * 4);
    const Bytes expected = read_bytes(encoded_size);
#else
    constexpr unsigned in_width = lanes;
    const unsigned input_count = encoded_size;
    const unsigned output_count = samples;
    const unsigned output_bytes = 0;  // This port returns samples, not a byte stream.
    const Bytes input = read_bytes(encoded_size);
    const Bytes expected = read_bytes(samples * 4);
#endif
    if (std::cin.peek() != EOF) throw std::runtime_error("extra input");

    dut.reset = 1;
    dut.io_in_valid = 0;
    dut.io_cfg_valid = 0;
    dut.io_out_ready = 1;
    dut.io_result_ready = 1;
    tick(dut);
    tick(dut);
    dut.reset = 0;
#ifdef ENCODE
    dut.io_cfg_bits_frame_contractVersion = 1;
    dut.io_cfg_bits_frame_frameId = 1;
    dut.io_cfg_bits_frame_inputCountKnown = 1;
    dut.io_cfg_bits_frame_inputItemCount = input_count;
    dut.io_cfg_bits_frame_sourceCountKnown = 1;
    dut.io_cfg_bits_frame_sourceItemCount = samples;
    dut.io_cfg_bits_frame_elementBits = 32;
    dut.io_cfg_bits_frame_signedData = 0;
    dut.io_cfg_bits_frame_flags = 0;
    dut.io_cfg_bits_errorBoundBits = bound;
#ifdef BOL1
    dut.io_cfg_bits_blockSize = 64;
#endif
#else
    dut.io_cfg_bits_contractVersion = 1;
    dut.io_cfg_bits_frameId = 1;
    dut.io_cfg_bits_inputCountKnown = 1;
    dut.io_cfg_bits_inputItemCount = input_count;
    dut.io_cfg_bits_sourceCountKnown = 1;
    dut.io_cfg_bits_sourceItemCount = samples;
    dut.io_cfg_bits_elementBits = 32;
    dut.io_cfg_bits_signedData = 0;
    dut.io_cfg_bits_flags = 0;
#endif
    dut.io_cfg_valid = 1;
    dut.eval();
    if (!dut.io_cfg_ready) throw std::runtime_error("configuration not accepted");
    tick(dut);
    dut.io_cfg_valid = 0;

    unsigned sent = 0, seen = 0;
    for (unsigned cycle = 1; cycle <= 4000000; ++cycle) {
        const unsigned n = std::min<unsigned>(in_width, input.size() - sent);
        dut.io_in_valid = n != 0;
        if (n) {
            dut.io_in_bits_frameStart = sent == 0;
            dut.io_in_bits_frameEnd = sent + n == input.size();
#ifdef ENCODE
            dut.io_in_bits_samples_0 = unpack(input, sent, n);
            dut.io_in_bits_nSamples = 1;
#else
            dut.io_in_bits_data = unpack(input, sent, n);
            dut.io_in_bits_nBytes = n;
#endif
        }
        dut.eval();
        if (dut.io_in_valid && dut.io_in_ready) sent += n;
        if (dut.io_out_valid) {
#ifdef ENCODE
            const unsigned size = dut.io_out_bits_nBytes;
            if (!size || size > lanes) throw std::runtime_error("invalid byte count");
            const uint32_t value = dut.io_out_bits_data;
#else
            if (dut.io_out_bits_nSamples != 1) throw std::runtime_error("invalid sample count");
            const unsigned size = 4;
            const uint32_t value = dut.io_out_bits_samples_0;
#endif
            if (dut.io_out_bits_frameStart != (seen == 0) ||
                dut.io_out_bits_frameEnd != (seen + size == expected.size()))
                throw std::runtime_error("incorrect frame boundary");
            for (unsigned i = 0; i < size; ++i) {
                if (seen >= expected.size() || expected[seen] != uint8_t(value >> (8 * i)))
                    throw std::runtime_error("output mismatch at byte " + std::to_string(seen));
                ++seen;
            }
        }
        if (dut.io_result_valid) {
            if (dut.io_result_bits_status != 0 || dut.io_result_bits_frameId != 1 ||
                dut.io_result_bits_inputItems != input_count ||
                dut.io_result_bits_outputItems_0 != output_count ||
                dut.io_result_bits_outputBytes_0 != output_bytes ||
                dut.io_result_bits_blockCount != samples / 64 ||
                sent != input.size() || seen != expected.size())
                throw std::runtime_error("failed frame or inconsistent completion counts");
            tick(dut);
            return cycle;
        }
        tick(dut);
    }
    throw std::runtime_error("frame timeout");
}

int main(int argc, char **argv) {
    try {
        if (argc != 3) throw std::runtime_error("expected encoded size and bound bits");
        const auto size = std::stoul(argv[1]);
        if (!size || size > 65536) throw std::runtime_error("invalid stream size");
        VerilatedContext context;
        context.threads(1);
        Vframe dut(&context);
        std::cout << run(dut, size, std::stoul(argv[2])) << '\n';
        dut.final();
    } catch (const std::exception &e) {
        std::cerr << e.what() << '\n';
        return 1;
    }
}
