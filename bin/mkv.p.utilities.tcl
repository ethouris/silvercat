


proc pexpand {arg {ulevel 2}} {
	# This trick should expand the list in place and pack
	# it back to the list. This replaces all first-level whitespaces
	# into single spaces.
	set cmd "subst {{$arg}}"
	#puts stderr "EXPANDING BY: $cmd"
	set code [catch {list {*}[uplevel $ulevel [list eval $cmd]]} result]
	#puts stderr "EXPANDED: $result"
	if {$code} {
		puts stderr "*** ERROR: can't expand: $result"
		puts stderr "*** available variables: [uplevel $ulevel [list info vars]]"
		error "Expanding '$arg'"
	}

	return [lindex $result 0]
}

proc pset {name args} {
    upvar $name var
	set args [lassign $args arg1]

    set var [[namespace current]::pexpand $arg1]
    foreach a $args {
		append var " [[namespace current]::pexpand $a]"
    }
	return $var
}

proc pshift {r_list {nelems 1}} {
	upvar $r_list list

	set len [llength $list]
	if {$len == 0 || $nelems <= 0} {
		return
	}
	set out [lrange $list 0 [expr {$nelems-1}]]
	set list [lrange $list $nelems end]
	return $out
}

proc RegexpJoinWords {a1 args} {
	set out "^($a1"
	foreach a $args {
		append out "|$a"
	}
	append out ")$"
	return $out
}

proc plremove {list item args} {
	if { $args == "" } {
		return [lsearch -not -all -inline -exact $list $item]
	}
	return [lsearch -not -all -inline -regexp $list [[namespace current]::RegexpJoinWords $item {*}$args]]
}

proc pset+ {name arg1 args} {
    upvar $name var
    append var " [[namespace current]::pexpand $arg1]"
    foreach a $args {
	append var " $a"
	 }
	return $var
}

proc pinit {name args} {
	upvar $name var
	if { [info exists var] } {
		return $var
	}

	uplevel [namespace current]::pset $name {*}$args
	
	return $var
}

proc phas {name} {
    upvar $name lname
    if {![info exists lname]} {
		return 0
    }
    return [string is true $lname]
}

proc pget {name {default ""}} {

	# If part of the name is indexed array, then
	# shift to its end before looking for a dot.
	# That is, don't include the index value in dot search.

	set endpar [string first ")" $name]
	if { $endpar != -1 } {
		set before [string range $name 0 $endpar]
		set name [string range $name $endpar+1 end]
	} else {
		set before ""
	}

	if { [string first . $name] != -1 } {
		set path [lassign [split $name .] name]
	} else {
		set path ""
	}

	# Restore name that was taken part from
	if { $endpar != -1 } {
		set name "$before$name"
	}

    upvar $name lname
    if {![info exists lname]} {
		return $default
    }

	# If the name appeared to be a Tcl array, process it differently
	if { [array exists lname] } {
		if { $path != "" } {
			# Take the 'path' as a full index, even if it contains spaces.
			set apath [array names lname -exact $path]
			if { $apath == "" } {
				return $default
			}

			return $lname($path)
		} else {
			return [array get lname]
		}
	}

	# So, it appeared to be a value...
	if { $path != "" } {

		if { [llength $lname] % 2 == 1 } {
		        # This is an odd list, so cannot be a dict
		        return $default
		}

		if { ![dict exists $lname {*}$path] } {
		        return $default
		}
		return [dict get $lname {*}$path]
	}

    return $lname
}

# Looks like general-purpose utility; consider merging with process-options.
proc ParseOptionsConfig {arglist scheme} {
	array set optscheme $scheme

	set values() ""
	set lastkey ""

	while {$arglist != ""} {
		set first [pshift arglist]
		## puts stderr "GRAB: '$first' - remain: $arglist"
		if {$first == "--"} {
			break
		}
		if {[string index $first 0] == "-"} {
			lappend options $first
			## puts stderr "OPTION: $first SCHEME: [pget optscheme($first) 0(default)]"
			if {[info exists optscheme($first)]} {
				if {$optscheme($first) == 1} {
					set arglist [lassign $arglist values($first)]
					## puts stderr "ARG: 1, val=$values($first), remain: $arglist"
				} elseif {$optscheme($first) == -1} {
					# Consume all up to the next option
					# Unless you get --, in which case others
					# are consumed with no regard of option
					## puts stderr "ARG: INF, CHECKING END: $arglist..."

					set trackopt yes
					set stopped no
					for {set i 0} {$i < [llength $arglist]} {incr i} {
						set v [lindex $arglist $i]
						## puts stderr "... '$v' - will track option: $trackopt"
						if {$trackopt} {
							if {[string index $v 0] == "-"} {
								if {$v == "--"} {
									## puts stderr "... NOOPT. val=$values($first) rem: will be added: [lrange $arglist $i+1 end]"
									set trackopt no
									continue
								}
								# Break here, remove used values
								set arglist [lrange $arglist $i end]
								#puts stderr "... v=$v STOP HERE. remain: $arglist"
								set stopped yes
								break
							}
						}
						## puts stderr "... val=[pget values($first)] ADDING: '$v', REMAIN: [lrange $arglist $i+1 end]"
						lappend values($first) $v
					}
					## puts stderr "ARG: INF: val=[pget values($first)] remain: $arglist"
					if {!$stopped} {
						#set values($first) $arglist
						set arglist ""
					}
				}
				# For 0 same as nonexistent: do not grab
			}
		} else {
			lappend values() $first
		}
	}

	return [array get values]
}


proc palias {name body} {
	set procbody "return \[$body {*}\$args\]"
	namespace inscope :: proc $name args $procbody
}

proc pdef {name args} {
	if { [llength $args] == 1 } {
		set args [lindex $args 0]
	}
	namespace inscope :: proc $name {} "return \[uplevel concat $args\]"
}

proc pdefv {name args} {
	set e [catch {expr $args} result]
	if { $e } {
		puts stderr "NOTE: '$args' can't be evaluated: $result"
		set result $args
	} 
	namespace inscope :: proc $name {} [list return $result]
}

proc pdefx {name arg} {
	namespace inscope :: proc $name {} "return \[uplevel expr {$arg}\]"
}

proc pwrite {filename contents} {
	set fd [open $filename w]
	puts $fd $contents
	close $fd
}

proc pread {filename} {
	set fd [open $filename r]
	set con [read $fd]
	close $fd
	return $con
}

proc pupdate {filename contents} {
	if { [file exists $filename] } {
		set oldcon [pread $filename]
		if { [string trim $oldcon] == [string trim $contents] } {
		        return 0
		}
	}
	pwrite $filename $contents
	return 1
}

# This function is directly copied from 'apply' Tcl manpage.
# Just wanted to be clear about it, although it doesn't kick, but...
proc pmaps {lambda list} {
	set result {}
	if { [llength $lambda] == 1 } {
		# Then it's a command name
		foreach item $list {
			lappend result [$lambda $item]
		}
	} else {
		foreach item $list {
			lappend result [apply $lambda $item]
		}
	}
	return $result
}

proc pmap {lambda list} {
	lassign $lambda arglist body
	if {$body == ""} {
		error "pmap: Not a lambda expression: '$lambda'"
	}
	if {[llength $arglist] != 1} {
		error "pmap: expected lambda with one argument, got '$arglist'"
	}
	#puts stderr "*DEBUG*:pmap: lmap $arglist {$list} { $body }"
	return [lmap $arglist $list $body]
}

# Some people do not like lambdas and prefer just argument number.
# This translates the "body" into a lambda

proc pbind {args} {
	# Unpack 1 level if necessary
	if { [llength $args] == 1} {
		set args [lindex $args 0]
	}

	# Now collect all information about the used % tags
	# They must exist as single tokens on the toplevel only.

	# Ok, the meaning is:
	# % - alias to %0
	# %* - all arguments, having variadic arguments
	# %<n> - nth argument


	# Mind a problem if __arg__ is already there, in
	set argpx __arg__
	set keeppx __keep__

	set found no
	if {[string first $argpx $args] != -1} {
		for {set i 65} {$i < 91} {incr i} {
			set argpx [format "__arg%c__" $i]
			if {[string first $argpx $args] != -1} {
				set found yes
				break
			}
		}
		if {!$found} {
			error "pbind: body must not contain __arg*__ named variables"
		}
	}

	# Pre-fetch %% to avoid replacement of % later
	set outbody [string map [list %% $keeppx] $args]

	# Now all % -> __arg__ and %% -> __keep__
	set outbody [string map [list % $argpx] $outbody]
	#puts stderr "DEBUG: phase1: '$outbody'"

	# Now all % -> __arg__ and %% -> %
	set outbody [string map [list $keeppx %] $outbody]
	#puts stderr "DEBUG: phase2: '$outbody'"

	set found no

	# Extract the numbers following __arg__; so
	# every __arg__3 is turned into [lindex $args 3]
	set match_indices [regexp -all -inline -indices "${argpx}(\[0-9\]*)" $outbody] 

	#puts stderr "DEBUG: match-indices: $match_indices"

	set out ""
	set lastend 0
	set end -1 ;# In case when $match_indices is empty
	foreach {argmatch submatch} $match_indices {
		lassign $argmatch abegin end
		lassign $submatch begin end

		# First, grab the string fragment in between
		if {$lastend < $abegin} {
			set send [expr $abegin-1]
			append out [string range $outbody $lastend $send]
		}

		if {$begin > $end} {
			# single __arg__ 
			append out "\$\{args\}"
		} else {
			# Identify the number
			set n [string range $outbody $begin $end]
			append out "\[lindex \$args $n\]"
		}
		#puts stderr "* pbind: append @$lastend + @$abegin-@${end}([string range $outbody $abegin $end]): $out"
		set lastend [expr {$end+1}]
	}
	if {$end < [string length $outbody]} {
		incr end
		append out [string range $outbody $end end]
		#puts stderr "* pbind: final append @$end-end([string range $outbody $end end]): $out"
	}
	return [list args $out]
}

proc pref {v_alias v_target} {
	uplevel 1 "upvar 0 $v_target $v_alias"
}

proc pfind {args} {
	# First, test if the last one is a list of directories or a mask
	set last [lindex $args end]
	if { [string first * $last] != -1 || [string first "\[" $last] != -1 || [string first ? $last] != -1 } {
		# This is a mask and it cannot be a directory.
		set masks $args
		set directories .
	} else {
		set masks [lrange $args 0 end-1]
		set directories [lindex $args end]
	}

	set outlist ""
	foreach d $directories {
		foreach m $masks {
		        if { $d == "." } {
		                set p $m
		        } else {
		                set p $d/$m
		        }
		        lappend outlist {*}[glob -nocomplain $p]
		}
	}

	return $outlist
}

proc psearch {files args} {
	set out ""

	foreach file $files {
		foreach dir $args {
		        lappend out {*}[glob -nocomplain [file join $dir $file]]
		}
	}

	return $out
}

proc pnormalize {relpath dir} {
	# Simple replacement for file normalize
	# when the path to which this one is relative
	# is not [pwd].

	if {[file pathtype $dir] != "absolute"} {
		set dir [file normalize $dir]
	}

	set cwd [pwd]
	cd $dir
	set path [file normalize $relpath]
	cd $cwd
	return $path
}

proc prelocate {path {wd .} {top ""}} {

	if { $wd == "." } {
		set wd [pwd]
	} else {
		set wd [file normalize $wd]
	}

	set cwd [pwd]
	cd $wd
	set norm [file normalize $path]
	cd $cwd

	if { $norm == $wd } {
		return .
	}

	if { $top != "" } {
		# This means that we want the relative path only
		# up to given "toplevel directory". If the 'norm'
		# path is not path that leads down the toplevel
		# directory, return absolute path.

		if { [file pathtype $top] ni {absolute} } {
			set top [file normalize $top]
		}

		if { [string first $top $norm] != 0 } {
			# equal to 0 means that $norm starts exactly from $top
			# Here it's not, which means, return absolute path
			return $norm
		}
	}

	set common 0
	set norm_parts [file split $norm]
	set b_parts [file split $wd]
	set max [expr {max([llength $norm_parts],[llength $b_parts])}]
	#puts "prelativize: NORM: $norm_parts B: $b_parts -- looking for diffs up to $max"
	while { [lindex $norm_parts $common] == [lindex $b_parts $common] } {
		incr common
		if { $common == $max } {
		        break
		}
	}

	set shift_norm_parts [lrange $norm_parts $common end]
	set overhead [expr {[llength $b_parts]-$common}]
	set uppath ""
	#$mkv::debug "Adding up-dir overhead: $overhead"
	if { $overhead > 0 } {
		set uppath [lrepeat $overhead ..]
	}
	set rpath [file join {*}$uppath {*}$shift_norm_parts]

	if { $rpath == "" } {
		return .
	}

	#$mkv::debug "Norma-localize in '$wd' $norm: $rpath"
	return $rpath
}


proc number-cores {} {
	# This should return some system-dependent number
	# of cores. This should be done some system-dependent
	# way, so far we'll just use
	# - on Linux-compliant systems (including Cygwin), use /proc/cpuinfo
	# - on Darwin, use sysctl hw.ncpu
	# - on others, return 2.

	switch -glob -- $::tcl_platform(os) {
		CYGWIN* - Linux {
			if {[auto_execok nproc] == ""} {
				error "The automatic core detection requires 'coreutils' to be installed."
			}
			set nc [exec nproc]
		}

		Darwin {
		    set nr [exec sysctl hw.ncpu]
		    set nc [string trim [lindex [split $nr :] 1]]
		}

		default {
		        set nc 2
		}
	}

	if { ![string is integer $nc] || $nc < 2 } {
		return 2
	}
	return $nc
}

proc pflat args {
	set target ""
	foreach el $args {
		append target "[string map {\n { }} $el] "
	}
	return $target
}

proc pluniq ls {
	set output ""

	foreach l $ls {
		if { $l ni $output } {
			lappend output $l
		}
	}
	return $output
}

proc pluappend {r_ls args} {
	upvar $r_ls ls
	if { ![info exists ls] } {
		set ls ""
	}
	foreach a $args {
		if { $a ni $ls } {
			lappend ls $a
		}
	}
	return $ls
}

proc puncomment text {
	set lines [split $text \n]
	set output {}
	foreach line $lines {
		set linetrimmed [string trimleft $line]
		if { [string index $linetrimmed 0] != "#" } {
		        lappend output $line
		}
	}
	return [join $output \n]
}

proc plist1 arg {
	set out ""
	set arg [string map {"\\\n" ""} $arg]

	 set lines [split $arg \n]
	 foreach l $lines {
		 #puts stderr "LINE: $l"
		 set lt [string trimleft $l]
		 if { [string index $lt 0] == "#" } {
		         continue
		 }

		# Escape the braces
		set l [string map {"\{" "\\\{" "\}" "\\\}" ";" "\\;"} $l]
		 set ol [uplevel "list $l"]
		 #puts stderr "OUTPUT LINE: $ol"
		 lappend out $ol
		 #puts stderr "STATE: $out"
	 }
 
	 #puts "RESULT: $out"
 
	 return [join $out \n]
}

proc plist args {
	if { [llength $args] == 1 } {
		return [uplevel [list [namespace current]::plist1 [lindex $args 0]]]
	}

	set out ""

	foreach a $args {
		lappend out [uplevel [list [namespace current]::plist1 $a]]
	}

	return $out
}

proc process-options {argv optargd {collect_longoption_args 0}} {

	set longoptions ""
	array set optargs $optargd
	set argv_length [llength $argv]
	set argv_index 0
	set skip_until -1

	# Set first all boolean options to false
	foreach {on ov} $optargd {
		if { [string index $ov 0] in {* - %} } {
			set varname [string range $ov 1 end]
			set tp [string index $ov 0]
		} else {
			set varname $ov
			set tp ""
		}

		#puts stderr "OPTION VARIABLE: ::$varname (type: $tp)"

		upvar $varname r_$varname
		if { ![info exists r_$varname] } {
			if { $tp == "*" } {
				set r_$varname 0
			} else {
				set r_$varname ""
			}
		}
	}

	set args ""
	set variables ""

	set in_option ""

	set okey ""
	foreach e $argv {
		set current_index $argv_index
		incr argv_index
		if {$current_index <= $skip_until} {
			continue
		}

		set follow ""
		set explicit_follow 0
		set continue 1
		# This is for the case when the whole body needs to be repeated
		# without getting to the next iteration
		while { $continue } {
			#puts stderr "process-options DEBUG: current arg: '$e'"

			# This variable is set only if there are more than 0 optargs for this option
			# The in_option contains: <name of the option> <how many arguments to grab>
			if { $in_option != "" } {
				lassign $in_option on ox tp
				set os [llength $optargs($on)]
				set pos [expr {$os-$ox}]
				set varname [lindex $optargs($on) $pos]
				if { $tp == "-" } {
					set varname [string range $varname 1 end]; # skip -
					#puts stderr "process-options DEBUG: in_option='$in_option' varname='$varname'"

					# This type is a key-value pair. So check the key.
					# if the key is empty, this step sets the key. If not,
					# this step sets the value under given key and clears
					# the key.

					if { $okey == "" } {
						set okey $e
						#puts stderr "process-options DEBUG: for var=$varname setting key=$okey, pick up the next value"
						break
					}
					#puts stderr "process-options DEBUG: have key=$okey, setting value='$e'"

					# If the key is set, then use the argument as a value to set
					if { [string index $e 0] == "-" } {
						error "process-options: '$on' must be followed by key and value. Use {+ value} if it starts from -."
					}
					#puts stderr "process-options DEBUG: in_option='$in_option' varname='$varname' dict($okey) $e"
					dict set r_$varname $okey $e
					set okey ""
				} elseif {$tp == "%"} {

					set varname [string range $varname 1 end]; # skip -
					if { [string index $e 0] == "-" } {
						# The list contains a next option. Finish
						break;
					}
					#puts stderr "process-options DEBUG: in_option='$in_option' varname='$varname' APPEND: $e"
					lappend r_$varname $e

					# Finish this argument, take on the next one.
					break
				} else {
					set r_$varname $e
					#puts stderr "OPTION: ::$varname = $e"
				}

				incr ox -1
				if { $ox == 0 } {
					set in_option ""
				} else {
					set in_option [list $on $ox $tp]
				}
				break ; # meaning, continue iterations
			} else {
				#puts stderr "NOTHING in in_option"
			}

			# Options start from - unless this is only -.
			if { [string index $e 0] == "-" && $e != "-" } {
				# Grab the next character:
				# - if this is "-", then take the whole word as option.
				# - otherwise, take a "one letter option"; if there are more
				# characters, treat it as its argument.
				if { [string index $e 1] != "-" } {

					# Option form -OARGUMENT (one dash, followed by other things)
					# MAKE e = "-O" follow = "ARGUMENT"

					set follow [string range $e 2 end]
					set e [string range $e 0 1]
				} elseif { [set pos [string first = $e 2]] != -1 } {

					# Otherwise we have --OPTION, check if you have --OPTION=ARGUMENT
					# If so, then make: e = "--OPTION" follow = "ARGUMENT"

					set follow [string range $e $pos+1 end]
					set e [string range $e 0 $pos-1]
					set explicit_follow 1
				}
				
				if { [info exists optargs($e)] } {
					set oa $optargs($e)
					if { [string index $oa 0] == "*" } {
						# boolean option. set to 1,default is 0
						set varname [string range $oa 1 end]
						set r_$varname 1
						#puts stderr "OPTION: ::$varname = true (boolean)"

						if { $follow != "" } {
							# If there was any string following the boolean option,
							# make it look like another option.
							set e "-$follow"
							set follow ""
							#puts stderr "OPTION FOLLOWING: $e"
							continue ; # repeat current iteration
						}
						break ;# continue iterations
					}

					set tp ""
					if { [string index $oa 0] == "-" } {
						set tp -
						set oa [string range $oa 1 end]
					}

					if { [string index $oa 0] == "%" } {
						set tp %
						set oa [string range $oa 1 end]
					}

					# Otherwise set the hook for the next iteration
					set in_option [list $e [llength $oa] $tp]

					if { $follow != "" } {
						set e $follow
						set follow ""
						#puts stderr "OPTION REPEATED: $e"
						continue ;# repeat current iteration, don't get argument from the argument list
					}

					break ; # meaning, continue iterations
				} elseif { [string range $e 0 1] == "--" } {
					if {$collect_longoption_args && !$explicit_follow} {
						set values {}
						set next_index $argv_index
						while {$next_index < $argv_length} {
							set next [lindex $argv $next_index]
							if {[string index $next 0] == "-" && $next != "-"} {
								break
							}
							lappend values $next
							incr next_index
						}
						if {[llength $values] > 0} {
							set follow $values
							set skip_until [expr {$next_index - 1}]
						}
					}
					lappend longoptions [string range $e 2 end] $follow
					break
				}

				# This is for command-line so this is ok.
				error "No such option: $e"
			}

			set varval [split $e =]
			if { [llength $varval] == 1 } {
				lappend args $e
			} else {
				lappend variables [lindex $varval 0] [lindex $varval 1]
			}

			break
		}
	}

	return [list $args $variables $longoptions]
}

proc help-options {help {width 80}} {

	set fortext {}
	set maxlen 0
	foreach l [split $help \n] {
		set l [string trim $l]
		if {$l == ""} {
			continue
		}
		set parts [split $l :]
		set parts [lassign $parts name]
		set txt [string trim [join $parts :]]
		set name [string trim $name]
		lappend fortext $name $txt
		set maxlen [expr {max($maxlen,[string length $name])}]
	}
	# This can be improved to maintain the maximum width
	# Simple version, skipped for now

	set output ""
	foreach {name txt} $fortext {
		if {$txt == ""} {
			append output "  $name\n"
		} else {
			append output [format "  %-${maxlen}s: %s\n" $name $txt]
		}
	}
	return $output
}

proc pass args { return $args }

proc pver {args} {

	# We need to be prepared that it will be used as:
	# 1.2>2.3 or 1.2 >2.3 or 1.2 > 2.3.
	# So, simply treat all arguments as a text and extract all using one regexp.

	if { ![regexp {([0-9\.]+)\S*\s*([!<>=]*)\s*([0-9\.]+)\S*} $args unu ver rel mver] } {
		error "pver: usage: <tested-version> \[relationship\] <template-version>, e.g. 1.3 >= 2.5.9"
	}

	set dist [package vcompare $ver $mver]
	if { $rel == "" } {
		set rel >=
	} elseif { $rel == "=" } {
		set rel ==
	} elseif { $rel == "<>" } {
		# Old Pascal/BASIC not-equal operator :)
		set rel !=
	}

	# Now we should have this <= >= == < >
	set fi [string index $rel 0]
	set ne [string index $rel 1]
	if { $fi ni {< > = !} || $ne ni {= ""} } {
		error "pver: incorrect version relation expression: '$rel' - use <>= based less-greater-equal expression"
	}

	return [expr $dist $rel 0]
}

# Forwarder for standard-method running cmdline app
proc prun args {
	if { [info proc vlog] != "" } {
		vlog "+run: $args"
	}
	exec 2>@stderr >@stdout {*}$args
}

# Return a list of transformed names from @c list.
# Elements are put into the place of % in @c format.
proc pdip {format list} {
	if {$format == ""} {
		error "pdip: format cannot be empty"
	}

	set pproc {string map "[list % \$n]" $format}
	set pproc [subst -nocommands $pproc]
	set pmap_cmd [namespace current]::pmap
	set lamda [list n $pproc]
	set post_list [[namespace current]::plist {*}$list]

	#puts stderr "*DEBUG* pdip: format=$format list=$list ;"
	#puts stderr "... lamda='$lamda' real-list=$post_list"

	set post [$pmap_cmd $lamda $post_list]
	#puts stderr "... processed: $post"
	return $post
}

# Returns first string from the list that is nonempty
proc psfirst args {
	foreach s $args {
		if { $s != "" } {
			return $s
		}
	}
}

# Usage:
#   pif CONDITION VALUE-IF-TRUE VALUE-IF-FALSE
# or:
#   pif CONDITION EXPRESSION ? VALUE-IF-TRUE : VALUE-IF-FALSE
# (Note spaces around ? and : )
proc pif args {
	set isq [lsearch -exact $args ?]
	if { $isq == -1 } {
		set rest [lassign $args cond iftrue iffalse]
		if {$rest != ""} {
			error "pif: with no operators, expected <condition> <true value> <false value>"
		}
	} else {
		set cond [lrange $args 0 $isq-1]
		set end [lsearch -start $isq -exact $args :]
		if { $end == -1 } {
			set iftrue [lrange $args $isq+1 end]
			set iffalse ""
		} else {
			set iftrue [lrange $args $isq+1 $end-1]
			set iffalse [lrange $args $end+1 end]
		}
	}
	#puts stderr "PIF: cond='$cond' ? '$iftrue' : '$iffalse'"

	# If both are empty, return 1 or 0, respectively
	# If only false is empty, make it an empty string.
	if { $iffalse == "" } {
		if {$iftrue == ""} {
			set iftrue 1
			set iffalse 0
		} else {
			set iffalse ""
		}
	}

	if {[uplevel expr $cond]} {
		return $iftrue
	}
	return $iffalse
}

proc pis {value pattern args} {
	if { [lindex $args 0] == "?" } {
		set rest [lrange $args 1 end]
	} else {
		set rest $args
	}

	set end [lsearch $rest :]
	if { $end == -1 } {
		set iftrue $rest
		set iffalse ""
	} elseif {$end == 0} {
		# : after ? of rider - remaininig part is else
		set iftrue ""
		set iffalse [lrange $rest 1 end]
	} else {
		set iftrue [lrange $rest 0 $end-1]
		set iffalse [lrange $rest $end+1 end]
	}

	#puts stderr "PIS: $value == $pattern ? '$iftrue' : '$iffalse'"

	set istrue 0

	if {$value == $pattern} {
		return $iftrue
	}
	
	if {[string match -nocase $pattern $value]} {
		return $iftrue
	}

	return $iffalse
}



proc dict:assert dic {
	set llen [llength $dic]
	if { $llen%2 == 1 } {
		if { $llen > 80 } {
			set dic [string range $dic 0 80]...
		}
		error "input doesn't look like a dictionary: '$dic'"
	}
}

proc dict:at {dic args} {
	dict:assert $dic
	if { ![dict exists $dic {*}$args] } {
		return ""
	}

	return [dict get $dic {*}$args]
}

proc dict:sel {dic args} {
	dict:assert $dic

	set pipe [lsearch $args |]

	# Special case: set 'since' to 0 if both pipe was first
	# element or wasn't supplied.
	set since [expr {$pipe+1}]

	# If pipe was the first key, skip it.
	if { $since == 1 } {
		set since 0
		set args [lrange $args 1 end]
	}

	if { $since == 0 } {
		set input $dic
	} else {
		set input [dict get $dic {*}[lrange $args 0 $since-2]]
		set args [lrange $args $since end]
	}

	set output ""
	set use_pattern ""
	set moreoptions yes
	foreach x $args {
		if { $use_pattern != "" } {
			if { $use_pattern == "glob" } {
				foreach k [dict keys $input $x] {
					lappend output {*}[dict get $input $k]
				}
				continue
			}
		} elseif { $x == "\\|" } {
			set x |
		} elseif { $x == "--" } {
			set moreoptions no
			continue
		} elseif { $moreoptions && [string index $x 0] == "-" } {
			# XXX Add also other resolution methods,
			# e.g. regexp, is, where
			switch -- [string range $x 1 end] {
				glob {
					set use_pattern "glob"
					continue
				}

				default {
					error "dict:sel: unknown option $x, use \\$x to pass through a value"
				}
			}
		}
		if { [dict exists $input $x] } {
			lappend output {*}[dict get $input $x]
		}
	}
	return $output
}

proc ppipe args {
	# Unpack 1 level if necessary
	if { [llength $args] == 1} {
		set args [lindex $args 0]
	}
	set esets ""
	set cset ""
	foreach arg $args {
		if { $arg == "|" } {
			lappend esets $cset
			set cset ""
		} elseif { $arg == "\\|" } {
			lappend cset |
		} else {
			lappend cset $arg
		}
	}
	lappend esets $cset
	#puts "PPIPE DEBUG: consolidated args: [list $esets]"

	set thru ""
	foreach cset $esets {
		set cmd ""
		set explicit no
		foreach c $cset {
			#puts "PPIPE DEBUG: ... '$c'"
			if { [string index $c 0] == "%" } {
				if { [string index $c 1] == "%" } {
					lappend cmd [string range $c 1 end]
				} elseif { $c == "%" } {
					lappend cmd $thru
					set explicit yes
				}
			} else {
				lappend cmd $c
			}
		}
		if {!$explicit && $thru != ""} {
			lappend cmd $thru
		}
		#puts "PPIPE DEBUG: exec: [list $cmd]"

		set thru [uplevel $cmd]
	}

	return $thru
}

proc psetp {var args} {
	upvar $var r_var
	set r_var [ppipe {*}$args]
}

proc dict:layout {layout list} {
	set output ""
	foreach k $layout v $list {
		dict set output $k $v
	}
	return $output
}

# The dict filter/key in Tcl 8.5 allows only ONE KEY pattern.
# We have to do do multiple times filtering.
# Only Tcl 8.6 allows multiple keys.
# Unfortunately the filtering is done by glob, and this doesn't allow alternatives.
if { $tcl_version < 8.6 } {
	proc dict:filterkey {dict args} {
		set out ""
		foreach k $args {
			lappend out {*}[dict filter $dict key $k]
		}
		return $out
	}
} else {
	proc dict:filterkey {dict args} {
		return [dict filter $dict key {*}$args]
	}
}

# Better switch.
# Allows to use variable expressions as patterns,
# uses slightly wrong list-parsing rules (odd elements
# must be single items explicitly).
proc pdispatch {value body} {
   foreach {key val} $body {
        set kv [uplevel subst $key]
        #puts stderr "TRACE KEY: $key -> $kv"
        lappend sw $kv $val
   }
   if {![info exists sw]} {
	   return
   }
   #puts stderr "TRACE: $sw"
   uplevel switch -- $value $sw
}


proc pswap {ra rb} {
	upvar $ra a
	upvar $rb b
	set a $b[set b $a; list]
	return
}


set public_export_util [puncomment {

	# Utility functions
	plremove
	pset
	pset+
	pinit
	pget
	phas
	palias
	pdef
	pdefv
	pdefx
	pwrite
	pread
	pupdate
	pexpand
	pfind
	psearch
	plist
	pmap
	pbind
	pref
	prelocate
	pnormalize
	puncomment
	pflat
	pluniq
	pluappend
	pass
	pver
	prun
	pdip
	psfirst
	pif
	pis
	psetp
	ppipe
	pswap
	pdispatch
	process-options
	pshift
	help-options
	number-cores
	dict:at
	dict:filterkey
	dict:sel
	dict:layout
}]

namespace export {*}$public_export_util

