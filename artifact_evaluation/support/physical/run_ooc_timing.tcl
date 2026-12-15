# ReMoZ | Implement one Verilog top out of context.
#
# Supply the top, period and target part. Use a fresh output directory
# for the checkpoints, timing and utilization reports, and summary CSV.
if {[llength $argv] < 5} {
  puts "Usage: vivado -mode batch -source run_ooc_timing.tcl -tclargs <name> <verilog> <period_ns> <out_dir> <top> ?part? ?clock_port? ?reset_port? ?timing_model? ?implementation_run? ?implementation_strategy? ?flatten_hierarchy?"
  exit 2
}

set name       [lindex $argv 0]
set verilog    [file normalize [lindex $argv 1]]
set period_ns  [lindex $argv 2]
set out_dir    [file normalize [lindex $argv 3]]
set top        [lindex $argv 4]
set part       "xcv80-lsva4737-2MHP-e-S"
set clock_port "clock"
set reset_port "reset"
set timing_model "internal"
set implementation_run 1
set implementation_strategy "default"
set flatten_hierarchy "rebuilt"
if {[llength $argv] >= 6} {
  set part [lindex $argv 5]
}
if {[llength $argv] >= 7} {
  set clock_port [lindex $argv 6]
}
if {[llength $argv] >= 8} {
  set reset_port [lindex $argv 7]
}
if {[llength $argv] >= 9} {
  set timing_model [lindex $argv 8]
}
if {[llength $argv] >= 10} {
  set implementation_run [lindex $argv 9]
}
if {[llength $argv] >= 11} {
  set implementation_strategy [lindex $argv 10]
}
if {[llength $argv] >= 12} {
  set flatten_hierarchy [lindex $argv 11]
}
if {$timing_model ni {"internal" "interface"}} {
  puts "ERROR: timing_model must be internal or interface"
  exit 2
}
if {$implementation_strategy ni {"default" "explore" "closure" "closure_netdelay" "boh_place2"}} {
  puts "ERROR: unknown implementation strategy: $implementation_strategy"
  exit 2
}
if {$flatten_hierarchy ni {"none" "rebuilt" "full"}} {
  puts "ERROR: flatten_hierarchy must be none, rebuilt, or full"
  exit 2
}
file mkdir $out_dir
set_param general.maxThreads 8

puts "MODULAR_TIMING_START name=$name period_ns=$period_ns top=$top part=$part timing_model=$timing_model implementation_run=$implementation_run implementation_strategy=$implementation_strategy flatten_hierarchy=$flatten_hierarchy verilog=$verilog"

create_project -in_memory -part $part
set source_dir [file dirname $verilog]
set verilog_sources [list $verilog]
foreach companion [lsort [glob -nocomplain -directory $source_dir *.v]] {
  if {[file normalize $companion] ne $verilog} {
    lappend verilog_sources [file normalize $companion]
  }
}
if {[info exists ::env(MODULAR_ADDITIONAL_VERILOG_DIRS)]} {
  foreach extra_dir [split $::env(MODULAR_ADDITIONAL_VERILOG_DIRS) ":"] {
    set normalized_extra [file normalize $extra_dir]
    foreach extra_source [lsort [glob -nocomplain -directory $normalized_extra *.v]] {
      if {[lsearch -exact $verilog_sources [file normalize $extra_source]] < 0} {
        lappend verilog_sources [file normalize $extra_source]
      }
    }
  }
}
puts "MODULAR_RTL_SOURCES $verilog_sources"
read_verilog $verilog_sources

set xdc_file [file join $out_dir "${name}_${period_ns}ns_clock.xdc"]
set xf [open $xdc_file w]
puts $xf "create_clock -name $clock_port -period $period_ns \[get_ports $clock_port\]"
puts $xf "set_false_path -from \[get_ports $reset_port\]"
if {$timing_model eq "interface"} {
  puts $xf "set_input_delay 0.0 -clock \[get_clocks $clock_port\] \[get_ports -filter {DIRECTION == IN && NAME != \"$clock_port\" && NAME != \"$reset_port\"}\]"
  puts $xf "set_output_delay 0.0 -clock \[get_clocks $clock_port\] \[get_ports -filter {DIRECTION == OUT}\]"
}
close $xf
read_xdc $xdc_file

synth_design -top $top -part $part -mode out_of_context -flatten_hierarchy $flatten_hierarchy
report_timing_summary -delay_type max -max_paths 20 -file [file join $out_dir "${name}_${period_ns}ns_post_synth_timing.rpt"]
report_utilization -file [file join $out_dir "${name}_${period_ns}ns_post_synth_util.rpt"]
write_checkpoint -force [file join $out_dir "${name}_${period_ns}ns_post_synth.dcp"]

if {$implementation_strategy eq "boh_place2"} {
  # Reopen the BOH checkpoint before placing. The extra 0.2 ns is a
  # placement margin only; routing and reporting use the original clock.
  if {$top ne "BlockOffsetHuffmanCompressor" || $flatten_hierarchy ne "full" ||
      $timing_model ne "internal" || $period_ns != 4.0} {error "Unexpected BOH control"}
  close_project
  set_param general.maxThreads 5
  open_checkpoint [file join $out_dir "${name}_${period_ns}ns_post_synth.dcp"]
  if {[get_property PART [current_design]] ne "xczu7ev-ffvc1156-2-e"} {error "Wrong device"}
  set clk [get_clocks clock]
  if {[llength $clk] != 1 || [get_property PERIOD $clk] != 4.0} {error "Wrong clock"}
}
opt_design
if {$implementation_strategy eq "boh_place2"} {
  set_clock_uncertainty -setup 0.200 [get_clocks clock]
  place_design -directive ExtraNetDelay_high
  phys_opt_design -directive AggressiveExplore
  phys_opt_design -directive AggressiveFanoutOpt
  set_clock_uncertainty -setup 0.0 [get_clocks clock]
  write_xdc saved.xdc
  route_design -directive NoTimingRelaxation
} elseif {$implementation_strategy eq "closure_netdelay"} {
  # Keep the same RTL and clock while using a no-relaxation routing pass for
  # route-dominated critical paths. Vivado 2025.2 no longer accepts the former
  # ExtraNetDelay_high placer directive and silently fell back to Default, so
  # request that observed placement behavior explicitly and reproducibly.
  place_design -directive Default
  phys_opt_design -directive AggressiveExplore
  route_design -directive NoTimingRelaxation
  phys_opt_design -directive AggressiveExplore
  route_design -directive NoTimingRelaxation
} elseif {$implementation_strategy eq "closure"} {
  # A second bounded physical-optimization/routing pass closes distributed
  # routing-dominated paths in the entropy-heavy BOH implementation. It uses
  # identical directives for every hierarchy policy to keep comparisons fair.
  place_design -directive Explore
  phys_opt_design -directive AggressiveExplore
  route_design -directive Explore
  phys_opt_design -directive AggressiveExplore
  route_design -directive Explore
} elseif {$implementation_strategy eq "explore"} {
  place_design -directive Explore
  phys_opt_design -directive AggressiveExplore
  route_design -directive Explore
} else {
  place_design
  phys_opt_design
  route_design
}

report_timing_summary -delay_type min_max -max_paths 50 -file [file join $out_dir "${name}_${period_ns}ns_post_route_timing.rpt"]
report_drc -file [file join $out_dir "${name}_${period_ns}ns_drc.rpt"]
report_utilization -file [file join $out_dir "${name}_${period_ns}ns_post_route_util.rpt"]
# Keep a compact instance-level view alongside the top totals. This makes it
# possible to join cycle attribution to physical ownership without retaining
# the much larger post-route checkpoint or Vivado project intermediates.
report_utilization -hierarchical -hierarchical_depth 4 -file [file join $out_dir "${name}_${period_ns}ns_post_route_hierarchical_util.rpt"]
report_clock_utilization -file [file join $out_dir "${name}_${period_ns}ns_clock_util.rpt"]
report_route_status -file [file join $out_dir "${name}_${period_ns}ns_route_status.rpt"]
write_checkpoint -force [file join $out_dir "${name}_${period_ns}ns_post_route.dcp"]

set setup_path [get_timing_paths -delay_type max -max_paths 1]
set wns NA
set fmax_mhz NA
if {[llength $setup_path] > 0} {
  set candidate_wns [get_property -quiet SLACK [lindex $setup_path 0]]
  if {[string is double -strict $candidate_wns]} {
    set wns $candidate_wns
    set required_delay [expr {$period_ns - $wns}]
    if {$required_delay > 0} {
      set fmax_mhz [expr {1000.0 / $required_delay}]
    }
  }
}

set whs NA
set hold_path [get_timing_paths -delay_type min -max_paths 1]
if {[llength $hold_path] > 0} {
  set candidate_whs [get_property -quiet SLACK [lindex $hold_path 0]]
  if {[string is double -strict $candidate_whs]} {
    set whs $candidate_whs
  }
}

set drc_errors 0
set drc_critical_warnings 0
set drc_warnings 0
foreach violation [get_drc_violations -quiet] {
  set severity [get_property -quiet SEVERITY $violation]
  if {$severity eq "Error"} {
    incr drc_errors
  } elseif {$severity eq "Critical Warning"} {
    incr drc_critical_warnings
  } elseif {$severity eq "Warning"} {
    incr drc_warnings
  }
}

set passes_setup 0
set passes_hold 0
if {$wns ne "NA" && $wns >= 0} { set passes_setup 1 }
if {$whs ne "NA" && $whs >= 0} { set passes_hold 1 }
set pass 0
if {$passes_setup && $passes_hold && $drc_errors == 0} {
  set pass 1
}

set summary_file [file join $out_dir "${name}_${period_ns}ns_summary.csv"]
set sf [open $summary_file w]
puts $sf "name,period_ns,target_mhz,wns_ns,estimated_fmax_mhz,passes_timing,part,timing_model,implementation_run,implementation_strategy,flatten_hierarchy,verilog,hold_wns_ns,passes_setup,passes_hold,drc_errors,drc_critical_warnings,drc_warnings"
puts $sf "$name,$period_ns,[expr {1000.0 / $period_ns}],$wns,$fmax_mhz,$pass,$part,$timing_model,$implementation_run,$implementation_strategy,$flatten_hierarchy,$verilog,$whs,$passes_setup,$passes_hold,$drc_errors,$drc_critical_warnings,$drc_warnings"
close $sf

puts "MODULAR_TIMING_RESULT name=$name period_ns=$period_ns target_mhz=[expr {1000.0 / $period_ns}] wns_ns=$wns hold_wns_ns=$whs estimated_fmax_mhz=$fmax_mhz passes_setup=$passes_setup passes_hold=$passes_hold drc_errors=$drc_errors drc_critical_warnings=$drc_critical_warnings drc_warnings=$drc_warnings passes_timing=$pass timing_model=$timing_model implementation_run=$implementation_run implementation_strategy=$implementation_strategy flatten_hierarchy=$flatten_hierarchy"
puts "MODULAR_TIMING_DONE report_dir=$out_dir"
