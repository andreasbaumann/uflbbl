#!/bin/sh
#
# run_boot_test_86box.sh [--not-headless] <bzImage> - unattended boot test
# in 86Box
#
# Same idea as 'run_boot_test.sh', but on 86Box instead of Qemu, which is the
# more faithful machine, it emulates a real 486 chipset and real floppy
# timing. Slower, a floppy takes a minute or two to read.
#
# 86Box has no monitor socket, so the floppy cannot be changed from outside,
# this test boots a single floppy only. Use 'run_boot_test.sh' for the
# multi floppy case. The emulator is driven over a virtual X display with
# xdotool, the kernel console is read from the pseudo terminal 86Box attaches
# to COM1, the marker 'UFLBBL_BOOT_OK' in there means the kernel booted.
#
#	tests/run_boot_test_86box.sh tests/bzImage
#
# With '--not-headless' the emulator runs on the DISPLAY you are sitting in
# front of instead of a virtual one, so the boot can be watched. Note that
# the test clicks into the 86Box window and presses keys, it takes the
# focus away from whatever else is on that screen.
#
# Environment:
#	MACHINE		86Box machine (default 'vli486sv2g', a VLSI 486)
#	CPU		cpu_family (default 'i486dx2')
#	CPU_SPEED	in Hz (default 40000000)
#	CPU_MULTI	clock multiplier (default 2)
#	MEM		memory in KB (default 65536)
#	BOOT_TIMEOUT	seconds to wait for the marker (default 300)
#	XDISPLAY	X display to use (default ':99')
#
# Pick the machine with care, the BIOS has to default drive A to 1.44MB.
# On a machine whose CMOS defaults to a 1.2MB 5.25in drive, for instance
# 'dtk486', the BIOS reads our 1.44MB image with the wrong geometry. It
# still boots, but every sector after the first track comes from the wrong
# place and the loader prints garbage, for example as a mangled kernel
# version string. That looks like a loader bug and is none.
#
# Exits 0 when the kernel booted, 1 otherwise. On failure the work directory
# with the floppy image, the console log and a screenshot is kept.

TESTS_DIR=`dirname "$0"`
TESTS_DIR=`cd "${TESTS_DIR}" && pwd`
BASE=`dirname "${TESTS_DIR}"`

KERNEL=
SERIAL_LOG=
HEADLESS=yes
KEEP_VIDEO=no
TEXT_VIDEO=no
MACHINE=${MACHINE:-vli486sv2g}
CPU=${CPU:-i486dx2}
CPU_SPEED=${CPU_SPEED:-40000000}
CPU_MULTI=${CPU_MULTI:-2}
MEM=${MEM:-65536}
BOOT_TIMEOUT=${BOOT_TIMEOUT:-300}
XDISPLAY=${XDISPLAY:-:99}

FLOPPY_SIZE=1474560
MARKER=UFLBBL_BOOT_OK

XVFB_PID=
BOX_PID=
CAT_PID=
KEEP=no

die() {
	echo "ERROR: $*" >&2
	exit 1
}

# in a window on a real screen, keep it up until somebody has looked at it
wait_for_key() {
	[ "${HEADLESS}" = no ] || return 0
	[ -t 0 ] || return 0
	printf 'press any key to close the emulator..'
	saved=`stty -g 2>/dev/null`
	stty raw -echo 2>/dev/null
	dd bs=1 count=1 >/dev/null 2>&1
	[ -n "${saved}" ] && stty "${saved}" 2>/dev/null
	echo
}

cleanup() {
	if [ -n "${SERIAL_LOG}" ] && [ -f "${CONSOLE}" ] ; then
		cp "${CONSOLE}" "${SERIAL_LOG}" \
			&& echo "kernel console log saved to ${SERIAL_LOG}"
	fi
	[ -n "${CAT_PID}" ] && kill "${CAT_PID}" 2>/dev/null
	[ -n "${BOX_PID}" ] && kill -9 "${BOX_PID}" 2>/dev/null
	[ -n "${XVFB_PID}" ] && kill -9 "${XVFB_PID}" 2>/dev/null
	if [ "${KEEP}" = no ] ; then
		rm -rf "${WORK}"
	else
		echo "work directory kept: ${WORK}"
	fi
}

for tool in nasm ld 86Box cpio tar xdotool magick stdbuf ; do
	command -v "${tool}" >/dev/null 2>&1 || die "'${tool}' not found"
done
while [ $# -gt 0 ] ; do
	case "$1" in
		--not-headless) HEADLESS=no ;;
		--serial-log) shift ; SERIAL_LOG=$1 ;;
		--keep-video-mode) KEEP_VIDEO=yes ;;
		-*) die "unknown option '$1'" ;;
		*) KERNEL=$1 ;;
	esac
	shift
done

if [ "${HEADLESS}" = no ] && [ "${KEEP_VIDEO}" = no ] ; then
	TEXT_VIDEO=yes
fi

if [ -z "${KERNEL}" ] ; then
	echo "usage: $0 [--not-headless] [--keep-video-mode]" >&2
	echo "       [--serial-log <file>] <bzImage>" >&2
	echo "       the kernel to boot has to be supplied, for instance the" >&2
	echo "       'bzImage' of a i486tcc-linux build" >&2
	exit 1
fi
[ -f "${KERNEL}" ] || die "kernel '${KERNEL}' not found"
KERNEL=`cd \`dirname "${KERNEL}"\` && pwd`/`basename "${KERNEL}"`

[ "${HEADLESS}" = no ] || command -v Xvfb >/dev/null 2>&1 || die "'Xvfb' not found"

WORK=`mktemp -d -t uflbbl86box.XXXXXX` || die "cannot create work directory"
trap cleanup EXIT INT TERM
CONSOLE="${WORK}/console.log"
SHOT="${WORK}/screen.png"

echo "assembling boot loader.."
( cd "${WORK}" && nasm -o boot.img "${BASE}/src/boot.asm" ) || die "cannot assemble boot loader"

echo "building test ramdisk.."
nasm -f elf32 -o "${WORK}/sinit.o" "${TESTS_DIR}/sinit.asm" || die "cannot assemble sinit"
ld -m elf_i386 -o "${WORK}/sinit" "${WORK}/sinit.o" || die "cannot link sinit"
mkdir -p "${WORK}/root/bin" "${WORK}/root/dev"
cp "${WORK}/sinit" "${WORK}/root/bin/sinit"
( cd "${WORK}/root" && find . -print0 | cpio --null -o -H newc --quiet ) > "${WORK}/ramdisk.img" \
	|| die "cannot create ramdisk"

echo "creating floppy.."
cd "${WORK}" || die "cannot enter work directory"
cp "${KERNEL}" bzImage || die "cannot copy kernel"

# 'vid_mode' in the kernel header, 0xfffd is ASK_VGA. The kernel then stops
# with 'Press <ENTER> to see video modes available, <SPACE> to continue, or
# wait 30 sec' before it touches the screen, so the boot loader output is
# still there to read. Without it the kernel switches to the graphics mode
# in the header right away (black screen), and even in plain text mode its
# own messages scroll the loader output away at once, 'KERNEL_CMD_LINE' has
# a 'console=tty0' in it
if [ "${TEXT_VIDEO}" = yes ] ; then
	printf '\375\377' | dd of=bzImage bs=1 seek=506 conv=notrunc status=none
	echo "  kernel set to ask for the video mode, it waits before it draws"
fi
touch EOF
tar -cf data.tar -b1 bzImage ramdisk.img EOF || die "cannot create tar"
cat boot.img data.tar > floppy.img
if [ `stat -c%s floppy.img` -gt "${FLOPPY_SIZE}" ] ; then
	die "the set does not fit on one floppy, 86Box cannot change disks, use run_boot_test.sh"
fi
truncate -s "${FLOPPY_SIZE}" floppy.img

# 'fdc_at' and 'check_bpb = 0' matter, our boot sector has no BPB, 86Box
# refuses to guess a geometry for it otherwise
cat > "${WORK}/86box.cfg" <<CFGEOF
[General]
confirm_reset = 0
vid_renderer = qt_software

[Machine]
machine = ${MACHINE}
cpu_family = ${CPU}
cpu_speed = ${CPU_SPEED}
cpu_multi = ${CPU_MULTI}
cpu_use_dynarec = 1
fpu_type = internal
mem_size = ${MEM}

[Video]
gfxcard = vga

[Input devices]
keyboard_type = keyboard_ps2
mouse_type = none

[Storage controllers]
fdc = fdc_at

[Floppy and CD-ROM drives]
fdd_01_type = 35_2hd
fdd_01_check_bpb = 0
fdd_01_fn = ${WORK}/floppy.img
fdd_02_type = none

[Virtual Console (COM) #1]
mode = 1

[Ports (COM & LPT)]
serial1_device = stdio
CFGEOF

echo "booting 86Box (machine ${MACHINE}, cpu ${CPU}, ${MEM}KB).."
if [ "${HEADLESS}" = yes ] ; then
	Xvfb "${XDISPLAY}" -screen 0 1024x768x24 >/dev/null 2>&1 &
	XVFB_PID=$!
	sleep 2
else
	[ -n "${DISPLAY}" ] || die "--not-headless needs a DISPLAY"
	XDISPLAY=${DISPLAY}
	echo "  running on your display ${XDISPLAY}, it will take the focus"
fi

ls /dev/pts > "${WORK}/pts_before"
DISPLAY="${XDISPLAY}" 86Box -C "${WORK}/86box.cfg" --noconfirm \
	--logfile "${WORK}/86box.log" >"${WORK}/stdout" 2>&1 &
BOX_PID=$!
sleep 8

# 86Box attaches the serial console to a fresh pseudo terminal, find it and
# read it, everything the kernel prints on COM1 ends up in the console log
ls /dev/pts > "${WORK}/pts_after"
PTS=`comm -13 "${WORK}/pts_before" "${WORK}/pts_after" | head -n 1`
if [ -n "${PTS}" ] ; then
	stdbuf -o0 cat "/dev/pts/${PTS}" > "${CONSOLE}" 2>/dev/null &
	CAT_PID=$!
	echo "  kernel console on /dev/pts/${PTS}"
else
	echo "  WARNING: no pseudo terminal found, the console cannot be read"
fi

# 86Box tells us about the serial port in a modal dialog and stays paused
# until it is acknowledged
DISPLAY="${XDISPLAY}" xdotool key Return 2>/dev/null
sleep 2

# a click into the emulated screen is needed before 86Box takes any key,
# giving the window the focus alone is not enough
WINDOW=`DISPLAY="${XDISPLAY}" xdotool search --name " - 86Box" | head -n 1`
[ -n "${WINDOW}" ] || die "cannot find the 86Box window"
DISPLAY="${XDISPLAY}" xdotool windowfocus "${WINDOW}" 2>/dev/null
DISPLAY="${XDISPLAY}" xdotool mousemove --window "${WINDOW}" 300 250 click 1 2>/dev/null
sleep 1

echo "waiting for the kernel to reach init (this takes minutes, real floppy timing).."
waited=0
while [ "${waited}" -lt "${BOOT_TIMEOUT}" ] ; do
	# a fresh machine has no CMOS yet, the BIOS complains and waits for F1.
	# The memory test takes a while, so we cannot press it once and hope,
	# keep pressing while the BIOS could still be up. F1 does no harm later.
	if [ "${waited}" -lt 120 ] ; then
		DISPLAY="${XDISPLAY}" xdotool key --window "${WINDOW}" F1 2>/dev/null
		DISPLAY="${XDISPLAY}" xdotool key F1 2>/dev/null
	fi
	if grep -a -q "${MARKER}" "${CONSOLE}" 2>/dev/null ; then
		echo
		echo "PASS: kernel booted and ran init from the ramdisk"
		grep -a -E "Linux version|Unpacking initramfs|Freeing initrd|${MARKER}" "${CONSOLE}"
		wait_for_key
		exit 0
	fi
	kill -0 "${BOX_PID}" 2>/dev/null || break
	sleep 5
	waited=`expr ${waited} + 5`
done

KEEP=yes
DISPLAY="${XDISPLAY}" magick import -window "${WINDOW:-root}" "${SHOT}" 2>/dev/null
echo
echo "FAIL: '${MARKER}' not seen within ${BOOT_TIMEOUT}s"
echo "screenshot: ${SHOT}"
echo "--- last lines of the kernel console ---"
tail -c 2000 "${CONSOLE}" 2>/dev/null
wait_for_key
exit 1
