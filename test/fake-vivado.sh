#!/bin/sh
set -eu

if [ "$*" = -version ]; then
  echo 'vivado v2025.2.1 (64-bit)'
  echo "SW Build ${FAKE_VIVADO_BUILD:-mock}"
  exit 0
fi
[ "$#" = 6 ]
[ "$1 $2 $3 $4 $5 $6" = '-mode batch -nojournal -nolog -source run.tcl' ]
[ -s design.v ] && [ -s clocks.xdc ]
echo 'fake Vivado test process'

case "${FAKE_VIVADO_MODE:-image}" in
  missing) exit 0 ;;
  ooc|unconstrained)
    grep -q -- '-mode out_of_context' run.tcl
    ! grep -q '^    place_design' run.tcl
    ;;
  image)
    ! grep -q -- '-mode out_of_context' run.tcl
    ;;
esac

event() {
  printf '%s\t%s\t%s\n' "$1" "$2" "$3" >> vivado-events.tsv
}

report() {
  cat > "${1}_utilization.rpt" <<'EOF'
| Site Type          | Used | Fixed | Available |
| Slice LUTs*        |   24 |     0 |     63400 |
|   LUT as Logic     |   24 |     0 |     63400 |
| Slice Registers    |   32 |     0 |    126800 |
| Register as Flip Flop | 31 |     0 |    126800 |
| Block RAM Tile     |  0.5 |     0 |       135 |
| DSPs               |    0 |     0 |       240 |
EOF
  if [ "${FAKE_VIVADO_MODE:-image}" = unconstrained ]; then
    wns=NA
    tns=NA
    whs=NA
    ths=NA
  elif [ "$1" = post_route ]; then
    wns=-0.125
    tns=-1.5
    whs=-0.10
    ths=-0.20
  else
    wns=9.25
    tns=0.0
    whs=-0.10
    ths=-0.20
  fi
  cat > "${1}_timing.rpt" <<EOF
| Design Timing Summary
| ---------------------
  WNS(ns)   TNS(ns)  TNS Failing Endpoints TNS Total Endpoints WHS(ns) THS(ns)
  -------   -------  --------------------- ------------------- ------- -------
  $wns      $tns                0                     10       $whs    $ths
| Intra Clock Table
EOF
  cat > "${1}_hierarchy.rpt" <<'EOF'
| Instance  | Module  | Total LUTs | FFs | RAMB36 | RAMB18 | DSP Blocks |
| blink     | (top)   |         24 |  31 |      0 |      1 |          0 |
|   counter | counter |         20 |  22 |      0 |      0 |          0 |
EOF
  printf 'schema\t1\nclock\t636c6b\t10.0\npath\tmax\t612f51\t622f44\t%s\n' "$wns" \
    > "${1}_evidence.tsv"
  if [ "$1" = post_route ]; then
    printf 'Mock raw DRC report\n' > post_route_drc.rpt
    printf 'drc\t2\t3\n' >> "${1}_evidence.tsv"
  fi
}

for stage in synth opt place route checks bitstream; do
  if ! grep -q "^  run_stage $stage {" run.tcl; then
    continue
  fi
  event "$stage" running 0
  if [ "${FAKE_VIVADO_MODE:-image}" = fail ]; then
    exit 17
  fi
  if [ -n "${FAKE_VIVADO_RELEASE:-}" ] && [ "$stage" = synth ]; then
    for attempt in $(seq 1 100); do
      [ -f "$FAKE_VIVADO_RELEASE" ] && break
      sleep 0.05
    done
    [ -f "$FAKE_VIVADO_RELEASE" ]
  fi
  case "$stage" in
    synth)
      printf 'fake checkpoint\n' > post_synth.dcp
      report post_synth
      if [ "${FAKE_VIVADO_MODE:-image}" = invalid ]; then
        mv post_synth.dcp actual.dcp
        ln -s actual.dcp post_synth.dcp
      fi
      ;;
    opt)
      [ -s post_synth.dcp ]
      ;;
    route)
      printf 'fake routed checkpoint\n' > post_route.dcp
      ;;
    checks)
      [ -s post_route.dcp ]
      report post_route
      ;;
    bitstream)
      if [ "${FAKE_VIVADO_MODE:-image}" = bitstream-fail ]; then
        exit 18
      fi
      printf 'fake bitstream\n' > design.bit
      ;;
  esac
  event "$stage" complete 12
done
