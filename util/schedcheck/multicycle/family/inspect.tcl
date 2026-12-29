# Query compiler data, keeping predicate uses separate from action uses.
namespace import ::Bluetcl::*
flags set {-verilog}
module load mkTop
proc emit {args} {
    puts [join $args "\t"]
}
foreach inst [submodule full mkTop] {
    lassign $inst name mod
    if {$mod ni {OpenSlot mkA mkB}} {continue}
    emit child $name $mod
    set users [lsearch -inline -index 0 $inst users]
    foreach use [lrange $users 1 end] {
        lassign $use method guard action instance
        foreach kind {guard action instance} {
            foreach owner [set $kind] {emit use $name $method $kind $owner}
        }
    }
    if {$mod ne "OpenSlot"} {
        foreach entry [schedule methodinfo $mod] {
            lassign $entry method relations
            foreach pair $relations {emit relation $name $method {*}$pair}
        }
    }
}
foreach mod [module list] {
    if {$mod ni {mkA mkB mkTop}} {continue}
    foreach pair [schedule pathinfo $mod] {
        lassign $pair inputs outputs
        foreach src $inputs {
            foreach dst $outputs {emit path $mod $src $dst}
        }
    }
}
foreach rule [module rules mkTop] {
    set info [rule full mkTop $rule]
    set guard [lindex [lsearch -inline -index 0 $info predicate] 1]
    emit rule $rule [join [regexp -all -inline {\S+} $guard] " "]
}
foreach owner [schedule execution mkTop] {emit execution $owner}
foreach pair [schedule urgency mkTop] {
    lassign $pair owner blockers
    foreach blocker $blockers {emit blocker $owner $blocker}
}
if {[file exists mkFlat.ba]} {
    module load mkFlat
    foreach owner [schedule execution mkFlat] {emit inline $owner}
}
