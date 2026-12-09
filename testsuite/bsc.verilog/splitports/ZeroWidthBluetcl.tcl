namespace import ::Bluetcl::*

flags set -verilog
bpackage load ZeroWidthArgs
puts "vsignals:"
foreach p [lsort [bpackage vsignals]] {
    puts "  $p"
}
module load sysZeroWidthArgs
puts "submod_mports:"
foreach sub [submodule full sysZeroWidthArgs] {
    set inst [lindex $sub 0]
    set mod  [lindex $sub 1]
    if { $mod eq "mkZeroWidthArgsSub" } {
        foreach field [lrange $sub 2 end] {
            if { [lindex $field 0] eq "mports" } {
                foreach mp [lsort [lindex $field 1]] {
                    puts "  $mp"
                }
            }
        }
    }
}
