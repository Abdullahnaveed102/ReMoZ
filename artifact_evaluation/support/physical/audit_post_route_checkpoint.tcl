# ReMoZ | Inspect a routed checkpoint without changing the design.
#
# Report setup and hold slack, clock count, design rule violations and
# routing status. Check the resulting reports as well as the CSV summary.
if {[llength $argv] != 3} {
  puts "Usage: vivado -mode batch -source audit_post_route_checkpoint.tcl -tclargs <dcp> <out_dir> <label>"
  exit 2
}

set dcp     [file normalize [lindex $argv 0]]
set out_dir [file normalize [lindex $argv 1]]
set label   [lindex $argv 2]
file mkdir $out_dir
set_param general.maxThreads 8

open_checkpoint $dcp

set timing_report [file join $out_dir "${label}_timing_min_max.rpt"]
set drc_report [file join $out_dir "${label}_drc.rpt"]
set route_report [file join $out_dir "${label}_route_status.rpt"]
set methodology_report [file join $out_dir "${label}_methodology.rpt"]
report_timing_summary -delay_type min_max -max_paths 50 -file $timing_report
report_drc -file $drc_report
report_route_status -file $route_report
report_methodology -file $methodology_report

set setup_wns NA
set setup_path [get_timing_paths -delay_type max -max_paths 1]
if {[llength $setup_path] > 0} {
  set candidate [get_property -quiet SLACK [lindex $setup_path 0]]
  if {[string is double -strict $candidate]} {
    set setup_wns $candidate
  }
}

set hold_wns NA
set hold_path [get_timing_paths -delay_type min -max_paths 1]
if {[llength $hold_path] > 0} {
  set candidate [get_property -quiet SLACK [lindex $hold_path 0]]
  if {[string is double -strict $candidate]} {
    set hold_wns $candidate
  }
}

# report_drc materializes the violation objects queried below. Keep severity
# counts separate so an Error can never disappear inside a warning total.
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

set clock_count [llength [get_clocks -quiet]]
set summary [file join $out_dir "${label}_post_route_audit.csv"]
set sf [open $summary w]
puts $sf "label,setup_wns_ns,hold_wns_ns,clock_count,drc_errors,drc_critical_warnings,drc_warnings,dcp,timing_report,drc_report,route_report,methodology_report"
puts $sf "$label,$setup_wns,$hold_wns,$clock_count,$drc_errors,$drc_critical_warnings,$drc_warnings,$dcp,$timing_report,$drc_report,$route_report,$methodology_report"
close $sf

puts "MODULAR_POST_ROUTE_AUDIT label=$label setup_wns_ns=$setup_wns hold_wns_ns=$hold_wns clock_count=$clock_count drc_errors=$drc_errors drc_critical_warnings=$drc_critical_warnings drc_warnings=$drc_warnings"
close_design
