#!/usr/bin/env bash

# Runs the VHDL testbench using the Vivado simulator (xvhdl, xelab, xsim).
# Same interface and status codes as the Questa version of this script.

set -u

DEFAULT_TIMEOUT='0' # 0 means no timeout
LIBRARY='%{LIBRARY}%'
SNAPSHOT='testbench_sim'
SIM_LOG='sim_output.log'

BAD_ARGS=2
MISSING_PROJ=3
DESIGN_COMPILE_FAILED=4
TESTBENCH_COMPILE_FAILED=5
SIMULATION_TIMEOUT=6
SIMULATION_FAILED=7
NO_TESTS=8
MISSING_XSIM=9
MISSING_XVHDL=10

function print_basic_usage {
    echo "Usage: test_vhdl.sh PROJ_DIR [-h|--help] [-v|--verbose] [-i|--interactive] [--time-limit=TL]"
}

function print_usage {
    print_basic_usage
    echo
    echo "Arguments:"
    echo "  PROJ_DIR           Path to the VHDL project directory"
    echo "  -h, --help         Print the help message and exit"
    echo "  -v, --verbose      Show the output from the VHDL compiler and simulator"
    echo "  -i, --interactive  Open the simulator GUI"
    echo "  --time-limit=TL    Set the timeout value to pass to the timeout command (default: $DEFAULT_TIMEOUT)"
    echo
    echo "Status codes:"
    echo "  $BAD_ARGS  Bad args"
    echo "  $MISSING_PROJ  Project could not be found"
    echo "  $DESIGN_COMPILE_FAILED  The design could not be compiled"
    echo "  $TESTBENCH_COMPILE_FAILED  The testbench could not be compiled"
    echo "  $SIMULATION_TIMEOUT  The simulation timed out"
    echo "  $SIMULATION_FAILED  The simulation failed (probably due to incorrect output from the design)"
    echo "  $NO_TESTS  No tests were found."
    echo "  $MISSING_XSIM  xelab or xsim does not seem to be available."
    echo "  $MISSING_XVHDL  xvhdl does not seem to be available."
}

function echoerr {
    >&2 echo "$1"
}

function usage_error {
    >&2 print_basic_usage
    echoerr ""
    echoerr "$1"
    exit "$BAD_ARGS"
}

function parse_args {
    for arg in "$@"; do
        if [[ "$arg" = "--help" ]] || [[ "$arg" = "-h" ]]; then
            print_usage
            exit 0
        fi
    done

    if [[ "$#" -lt 1 ]]; then
        usage_error "Missing required argument PROJ_DIR."
    fi
    proj_dir="$1"
    if [[ "$proj_dir" == -* ]]; then
        usage_error "Flags must come after PROJ_DIR."
    fi

    verbose_mode='false'
    interactive_mode='false'
    time_limit="$DEFAULT_TIMEOUT"
    for arg in "${@:2}"; do
        if [[ "$arg" = "--verbose" ]] || [[ "$arg" = "-v" ]]; then
            verbose_mode='true'
        elif [[ "$arg" = "--interactive" ]] || [[ "$arg" = "-i" ]]; then
            interactive_mode='true'
        elif [[ "$arg" =~ ^--time-limit= ]]; then
            time_limit="${arg#--time-limit=}"
        else
            usage_error "Unrecognized argument: $arg"
        fi
    done
}

function compile {
    echo "Compiling" "$@"
    xvhdl --work "$LIBRARY" "$@"
}

function exit_if_missing {
    command -v "$1" >/dev/null 2>&1 || {
        echoerr "The command '$1' was not found. Is Vivado installed and in your PATH?"
        exit "$2"
    }
}

function design_files {
    # xvhdl needs the files in dependency order, which Sirop writes to
    # compile_order.txt
    if [[ -e './compile_order.txt' ]]; then
        cat './compile_order.txt'
    else
        ls design/*.vhd
    fi
}

function run_simulation {
    if [[ "$interactive_mode" == 'true' ]]; then
        printf 'add_wave {/testbench/*}\nadd_wave {/testbench/DUT/*}\nrun all\n' > xsim_gui.tcl
        xsim "$SNAPSHOT" --gui --tclbatch xsim_gui.tcl
        return
    fi

    timeout "$time_limit" xsim "$SNAPSHOT" --runall 2>&1 | tee "$SIM_LOG"
    local sim_status="${PIPESTATUS[0]}"
    if [[ "$sim_status" -ne 0 ]]; then
        return "$sim_status"
    fi
    # xsim exits with status 0 even if an assertion fails, so check its output
    # for assertions with severity error or failure (and for simulator errors)
    if grep -qE '(^|[[:space:]])(Error|Failure|ERROR|FATAL_ERROR):' "$SIM_LOG"; then
        return 1
    fi
}

function main {
    cd "$proj_dir" || {
        echoerr "Failed to move to directory $proj_dir. Does it exist?"
        exit "$MISSING_PROJ"
    }

    if [[ ! -d "./test/" ]]; then
        echoerr "The project does not have a test/ directory."
        exit "$NO_TESTS"
    fi

    # shellcheck disable=SC2162
    { find ./test/ -name '*.vhd' | read ; } || {
        echoerr "No .vhd files found in the test/ directory."
        exit "$NO_TESTS"
    }

    exit_if_missing xvhdl "$MISSING_XVHDL"
    exit_if_missing xelab "$MISSING_XSIM"
    exit_if_missing xsim "$MISSING_XSIM"

    echo ""
    # shellcheck disable=SC2046
    compile $(design_files) || {
        echoerr "Failed to compile design."
        exit "$DESIGN_COMPILE_FAILED"
    }

    echo ""
    compile test/*.vhd || {
        echoerr "Failed to compile testbench."
        exit "$TESTBENCH_COMPILE_FAILED"
    }

    echo ""
    echo "Elaborating..."
    xelab --debug typical -L "$LIBRARY" -s "$SNAPSHOT" "$LIBRARY.testbench" || {
        echoerr "Failed to elaborate the testbench."
        exit "$SIMULATION_FAILED"
    }

    echo ""
    echo "Running simulation..."
    run_simulation || {
        sim_status="$?"
        case "$sim_status" in
          124)
            echoerr "Simulation timed out. Is there an infinite loop?"
            exit "$SIMULATION_TIMEOUT"
            ;;
          *)
            echoerr "Simulation failed (code $sim_status). See $SIM_LOG for details."
            exit "$SIMULATION_FAILED"
            ;;
        esac
    }
}

parse_args "$@"
if [[ "$verbose_mode" = "true" ]]; then
    main && echo "All good :D"
else
    main > /dev/null 2>&1
fi
