`timescale 1ns/1ps

// ReMoZ | Exercise the SZ3 FP32 path with the AMD Zstandard cores.
// The runner supplies frame data and lengths. Define R90_INVERSE to feed
// the encoded bytes back through the decoder instead of the encoder.
module r90_sz3_fp32_amd_gate_tb;
  localparam integer MAX_FRAMES = 8;
  localparam integer MAX_INPUT = 262144;
  localparam integer TIMEOUT_CYCLES = 10000000;
  reg clock = 0, reset = 1;
  always #1.6665 clock = ~clock;
  reg io_cfg_valid = 0;
  wire io_cfg_ready;
  reg [15:0] io_cfg_bits_frameId = 0;
  reg [12:0] io_cfg_bits_sampleCount = 0;
  reg [31:0] io_cfg_bits_errorBoundBits = 0;
  reg [15:0] io_cfg_bits_fileByteCount = 0;
  reg io_in_valid = 0;
  wire io_in_ready;
  reg [31:0] io_in_bits_samples_0 = 0;
  reg [7:0] io_in_bits_data = 0;
  reg io_in_bits_nSamples = 1, io_in_bits_nBytes = 1;
  reg io_in_bits_frameStart = 0, io_in_bits_frameEnd = 0;
  reg io_out_ready = 0;
  wire io_out_valid;
  wire [31:0] io_out_bits_samples_0;
  wire [7:0] io_out_bits_data;
  wire io_out_bits_nSamples, io_out_bits_nBytes;
  wire io_out_bits_frameStart, io_out_bits_frameEnd;
  reg io_result_ready = 0;
  wire io_result_valid;
  wire [15:0] io_result_bits_frameId, io_result_bits_sourceId;
  wire [3:0] io_result_bits_status;
  wire [63:0] io_result_bits_inputItems, io_result_bits_outputItems_0;
  wire [63:0] io_result_bits_outputBytes_0;
  wire [31:0] io_result_bits_blockCount;

`ifdef R90_INVERSE
  Sz3Binary32AmdCompressedZstdDecompressor dut (
    .clock(clock), .reset(reset),
    .io_cfg_ready(io_cfg_ready), .io_cfg_valid(io_cfg_valid),
    .io_cfg_bits_frameId(io_cfg_bits_frameId),
    .io_cfg_bits_fileByteCount(io_cfg_bits_fileByteCount),
    .io_in_ready(io_in_ready), .io_in_valid(io_in_valid),
    .io_in_bits_data(io_in_bits_data), .io_in_bits_nBytes(io_in_bits_nBytes),
    .io_in_bits_frameStart(io_in_bits_frameStart),
    .io_in_bits_frameEnd(io_in_bits_frameEnd),
    .io_out_ready(io_out_ready), .io_out_valid(io_out_valid),
    .io_out_bits_samples_0(io_out_bits_samples_0),
    .io_out_bits_nSamples(io_out_bits_nSamples),
`else
  Sz3Binary32AmdCompressedZstdCompressor dut (
    .clock(clock), .reset(reset),
    .io_cfg_ready(io_cfg_ready), .io_cfg_valid(io_cfg_valid),
    .io_cfg_bits_frameId(io_cfg_bits_frameId),
    .io_cfg_bits_sampleCount(io_cfg_bits_sampleCount),
    .io_cfg_bits_errorBoundBits(io_cfg_bits_errorBoundBits),
    .io_in_ready(io_in_ready), .io_in_valid(io_in_valid),
    .io_in_bits_samples_0(io_in_bits_samples_0),
    .io_in_bits_nSamples(io_in_bits_nSamples),
    .io_in_bits_frameStart(io_in_bits_frameStart),
    .io_in_bits_frameEnd(io_in_bits_frameEnd),
    .io_out_ready(io_out_ready), .io_out_valid(io_out_valid),
    .io_out_bits_data(io_out_bits_data), .io_out_bits_nBytes(io_out_bits_nBytes),
`endif
    .io_out_bits_frameStart(io_out_bits_frameStart),
    .io_out_bits_frameEnd(io_out_bits_frameEnd),
    .io_result_ready(io_result_ready), .io_result_valid(io_result_valid),
    .io_result_bits_frameId(io_result_bits_frameId),
    .io_result_bits_status(io_result_bits_status),
    .io_result_bits_sourceId(io_result_bits_sourceId),
    .io_result_bits_inputItems(io_result_bits_inputItems),
    .io_result_bits_outputItems_0(io_result_bits_outputItems_0),
    .io_result_bits_outputBytes_0(io_result_bits_outputBytes_0),
    .io_result_bits_blockCount(io_result_bits_blockCount)
  );
  reg [31:0] input_words [0:MAX_INPUT-1];
  reg [31:0] sample_counts [0:MAX_FRAMES-1];
  reg [31:0] frame_ids [0:MAX_FRAMES-1];
  reg [31:0] bounds [0:MAX_FRAMES-1];
  reg [31:0] frame_sizes [0:MAX_FRAMES-1];
  integer frame_count, output_file, sizes_file;
  integer backend_reset_probe = 1;
`ifndef R90_INVERSE
  integer staged_file, staged_sizes_file, staged_count = 0;
  integer backend_file, backend_sizes_file, backend_count = 0;
`endif
  integer cycles = 0, outputs = 0, frame_outputs = 0;
  integer completed_outputs = 0, completed_results = 0;
  integer result_hold = 0, output_stalls = 0, result_stalls = 0;
  integer frame_index, index, offset = 0, input_count;
  reg checking = 0, stalled_output = 0, stalled_result = 0;
  reg backend_probe_seen = 0;
  reg [34:0] held_output;
  reg [259:0] held_result;
  wire [259:0] result_fields = {io_result_bits_frameId, io_result_bits_status,
    io_result_bits_sourceId, io_result_bits_inputItems,
    io_result_bits_outputItems_0, io_result_bits_outputBytes_0,
    io_result_bits_blockCount};
`ifdef R90_INVERSE
  wire [34:0] output_fields = {io_out_bits_samples_0, io_out_bits_nSamples,
    io_out_bits_frameStart, io_out_bits_frameEnd};
`else
  wire [34:0] output_fields = {24'b0, io_out_bits_data, io_out_bits_nBytes,
    io_out_bits_frameStart, io_out_bits_frameEnd};
`endif
  always @(negedge clock) begin
    io_out_ready = !reset && ((cycles % 7) != 1) && ((cycles % 19) != 9);
    // Every result is deliberately held for eight cycles, not probabilistically.
    io_result_ready = !reset && (result_hold >= 8);
  end
  always @(posedge clock) begin
    if (reset) begin
      backend_probe_seen <= 0;
      stalled_output <= 0;
      stalled_result <= 0;
      result_hold <= 0;
    end else begin
      if (dut.implementation.implementation_io_zstdInput_valid &&
          dut.implementation.implementation_io_zstdInput_ready)
        backend_probe_seen <= 1;
      cycles <= cycles + 1;
      if (cycles >= TIMEOUT_CYCLES)
        $fatal(1, "R90 FP32 AMD timeout outputs=%0d results=%0d checking=%0d backend_seen=%0d", outputs, completed_results, checking, backend_probe_seen);
      if (checking) begin
`ifndef R90_INVERSE
        if (dut.implementation.zstd_io_out_valid && dut.implementation.zstd_io_out_ready) begin
          $fwrite(backend_file, "%c", dut.implementation.zstd_io_out_bits_data);
          backend_count <= backend_count + 1;
          if (dut.implementation.zstd_io_out_bits_frameEnd) begin
            $fwrite(backend_sizes_file, "%08x\n", backend_count + 1);
            backend_count <= 0;
          end
        end
        if (dut.implementation.implementation_io_zstdInput_valid &&
            dut.implementation.implementation_io_zstdInput_ready) begin
          $fwrite(staged_file, "%c", dut.implementation.implementation_io_zstdInput_bits_data);
          staged_count <= staged_count + 1;
          if (dut.implementation.implementation_io_zstdInput_bits_frameEnd) begin
            $fwrite(staged_sizes_file, "%08x\n", staged_count + 1);
            staged_count <= 0;
          end
        end
`endif
        if (stalled_output && (!io_out_valid || output_fields !== held_output))
          $fatal(1, "R90 output changed under backpressure");
        if (stalled_result && (!io_result_valid || result_fields !== held_result))
          $fatal(1, "R90 result changed under backpressure");
        stalled_output <= io_out_valid && !io_out_ready;
        stalled_result <= io_result_valid && !io_result_ready;
        if (io_out_valid && !io_out_ready) begin
          held_output <= output_fields;
          output_stalls <= output_stalls + 1;
        end
        if (io_result_valid && !io_result_ready) begin
          held_result <= result_fields;
          result_hold <= result_hold + 1;
          result_stalls <= result_stalls + 1;
        end
        if (io_out_valid && io_out_ready) begin
          if ((frame_outputs == 0) != io_out_bits_frameStart)
            $fatal(1, "R90 invalid frameStart");
`ifdef R90_INVERSE
          if (io_out_bits_nSamples !== 1'b1)
            $fatal(1, "R90 invalid sample count");
          if (io_out_bits_frameEnd !=
              (frame_outputs + 1 == sample_counts[completed_outputs]))
            $fatal(1, "R90 invalid inverse frameEnd");
          $fwrite(output_file, "%08x\n", io_out_bits_samples_0);
`else
          if (io_out_bits_nBytes !== 1'b1)
            $fatal(1, "R90 invalid byte count");
          $fwrite(output_file, "%c", io_out_bits_data);
`endif
          outputs <= outputs + 1;
          frame_outputs <= frame_outputs + 1;
          if (io_out_bits_frameEnd) begin
            $fwrite(sizes_file, "%08x\n", frame_outputs + 1);
            completed_outputs <= completed_outputs + 1;
            frame_outputs <= 0;
          end
        end
        if (io_result_valid && io_result_ready) begin
          if (io_result_bits_status !== 4'd0)
            $fatal(1, "R90 result status=%0d frame=%0d", io_result_bits_status, completed_results);
          if (io_result_bits_frameId !== frame_ids[completed_results][15:0])
            $fatal(1, "R90 result ID mismatch");
`ifdef R90_INVERSE
          if (io_result_bits_outputItems_0 !== sample_counts[completed_results])
            $fatal(1, "R90 inverse result sample count mismatch");
`else
          if (io_result_bits_inputItems !== sample_counts[completed_results])
            $fatal(1, "R90 forward result sample count mismatch");
`endif
          completed_results <= completed_results + 1;
          result_hold <= 0;
        end
      end
    end
  end
  task configure(input integer which, input integer probe);
    begin
      @(negedge clock);
      io_cfg_bits_frameId = probe ? 16'hfffe : frame_ids[which][15:0];
      io_cfg_bits_sampleCount = probe ? 13'd16 : sample_counts[which][12:0];
      io_cfg_bits_errorBoundBits = bounds[which];
      io_cfg_bits_fileByteCount = frame_sizes[which][15:0];
      io_cfg_valid = 1;
      @(posedge clock);
      while (!io_cfg_ready) @(posedge clock);
      @(negedge clock); io_cfg_valid = 0;
    end
  endtask
  task offer(input integer address, input integer first, input integer last);
    begin
      @(negedge clock);
      io_in_bits_samples_0 = input_words[address];
      io_in_bits_data = input_words[address][7:0];
      io_in_bits_frameStart = first;
      io_in_bits_frameEnd = last;
      io_in_valid = 1;
      @(posedge clock);
      while (!io_in_ready) @(posedge clock);
      @(negedge clock); io_in_valid = 0;
    end
  endtask
  initial begin
    if (!$value$plusargs("FRAMES=%d", frame_count) ||
        frame_count < 1 || frame_count > MAX_FRAMES)
      $fatal(1, "R90 missing/invalid FRAMES");
    if ($value$plusargs("BACKEND_RESET=%d", backend_reset_probe)) begin end
    $readmemh("input.hex", input_words);
    $readmemh("sample_counts.hex", sample_counts);
    $readmemh("frame_ids.hex", frame_ids);
    $readmemh("bounds.hex", bounds);
    $readmemh("input_sizes.hex", frame_sizes);
`ifdef R90_INVERSE
    output_file = $fopen("reconstructed_fp32.hex", "w");
`else
    output_file = $fopen("compressed.sz3.concat", "wb");
    staged_file = $fopen("staged.concat.bin", "wb");
    staged_sizes_file = $fopen("staged_sizes.hex", "w");
    backend_file = $fopen("amd_backend.concat.bin", "wb");
    backend_sizes_file = $fopen("amd_backend_sizes.hex", "w");
`endif
    sizes_file = $fopen("output_sizes.hex", "w");
    if (!output_file || !sizes_file) $fatal(1, "R90 output creation failed");
    repeat (20) @(posedge clock);
    @(negedge clock); reset = 0;
    // Abort after bytes actually enter the AMD backend, not just at the
    // outer command/input boundary. No abandoned output enters the scoreboard.
    configure(0, backend_reset_probe);
    if (!backend_reset_probe) begin
      for (index = 0; index < 4; index = index + 1) offer(index, index == 0, 0);
    end else begin
`ifdef R90_INVERSE
    input_count = frame_sizes[0];
`else
    input_count = 16;
`endif
    // The inverse streams its payload to AMD while accepting the file. Stop
    // feeding at the first observed backend handshake; waiting until the whole
    // file has been offered can miss every handshake and is not an abort test.
    for (index = 0; index < input_count
`ifdef R90_INVERSE
         && !backend_probe_seen
`endif
         ; index = index + 1)
      offer(index, index == 0, index == input_count - 1);
    while (!backend_probe_seen) @(posedge clock);
    $display("R90_BACKEND_ABORT input_beats=%0d", index);
    repeat (8) @(posedge clock);
    end
    @(negedge clock); reset = 1;
    repeat (20) @(posedge clock);
    @(negedge clock); reset = 0; checking = 1;
    for (frame_index = 0; frame_index < frame_count; frame_index = frame_index + 1) begin
      configure(frame_index, 0);
`ifdef R90_INVERSE
      input_count = frame_sizes[frame_index];
`else
      input_count = sample_counts[frame_index];
`endif
      for (index = 0; index < input_count; index = index + 1) begin
        if (((index + frame_index) % 17) == 5) repeat (2) @(negedge clock);
        offer(offset + index, index == 0, index == input_count - 1);
      end
      offset = offset + input_count;
      while (completed_outputs <= frame_index || completed_results <= frame_index)
        @(negedge clock);
      repeat (3) @(negedge clock);
    end
    if (output_stalls == 0 || result_stalls < 8 * frame_count)
      $fatal(1, "R90 backpressure not exercised");
    $fclose(output_file); $fclose(sizes_file);
`ifndef R90_INVERSE
    $fclose(staged_file); $fclose(staged_sizes_file);
    $fclose(backend_file); $fclose(backend_sizes_file);
`endif
    $display("EXACT_RTL_PASS profile=sz3_ieee_binary32_4096_amd_zstd frames=%0d outputs=%0d cycles=%0d output_stalls=%0d result_stalls=%0d partial_reset=1 backend_active_reset=%0d",
      frame_count, outputs, cycles, output_stalls, result_stalls, backend_reset_probe);
    $finish;
  end
endmodule
