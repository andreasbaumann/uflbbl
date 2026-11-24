#!/bin/sh
#
# run_boot_test.sh [--not-headless] <bzImage> - unattended boot test for the
# floppy boot loader
#
# Builds a bootable floppy set from 'src/boot.asm' and the kernel you pass in,
# there is no kernel in this repository, use the one you want to boot. It boots
# it in Qemu without a display and reports whether the kernel came up far
# enough to run the init in the ramdisk. Floppies are changed automatically
# over the Qemu monitor, so no interaction is needed.
#
# The ramdisk holds a single static binary at '/bin/sinit' (see 'sinit.asm'),
# matching the 'rdinit' in 'KERNEL_CMD_LINE' in 'boot.asm'. It prints
# 'UFLBBL_BOOT_OK' on the serial console, which is what this script waits for,
# and then powers the machine off.
#
#	tests/run_boot_test.sh ../i486tcc-linux/bzImage
#
# With '--not-headless' Qemu opens its window so the boot can be watched,
# the floppies are still changed automatically. This needs a DISPLAY.
#
# Environment:
#	CPU		Qemu '-cpu' (default '486')
#	MEM		Qemu '-m' (default '24M')
#	MACHINE		Qemu '-machine' (default 'isapc')
#	PAD_KB		pad the ramdisk by N KB, use this to grow the set over
#			the 1.44MB boundary and exercise the floppy change code
#	BOOT_TIMEOUT	seconds to wait for the marker (default 120)
#	DISPLAY_BACKEND	Qemu '-display' for '--not-headless' (default 'gtk')
#
# Exits 0 when the kernel booted, 1 otherwise. On failure the work directory
# with the floppy images, the serial log and a screen dump is kept.

TESTS_DIR=`dirname "$0"`
TESTS_DIR=`cd "${TESTS_DIR}" && pwd`
BASE=`dirname "${TESTS_DIR}"`

KERNEL=
SERIAL_LOG=
HEADLESS=yes
KEEP_VIDEO=no
TEXT_VIDEO=no
CPU=${CPU:-486}
MEM=${MEM:-24M}
MACHINE=${MACHINE:-isapc}
PAD_KB=${PAD_KB:-0}
BOOT_TIMEOUT=${BOOT_TIMEOUT:-120}
DISPLAY_BACKEND=${DISPLAY_BACKEND:-gtk}

FLOPPY_SIZE=1474560
MARKER=UFLBBL_BOOT_OK

QEMU_PID=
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
	if [ -n "${SERIAL_LOG}" ] && [ -f "${SERIAL}" ] ; then
		cp "${SERIAL}" "${SERIAL_LOG}" \
			&& echo "serial log saved to ${SERIAL_LOG}"
	fi
	if [ -n "${QEMU_PID}" ] ; then
		kill "${QEMU_PID}" 2>/dev/null
		wait "${QEMU_PID}" 2>/dev/null
	fi
	if [ "${KEEP}" = no ] ; then
		rm -rf "${WORK}"
	else
		echo "work directory kept: ${WORK}"
	fi
}

for tool in nasm ld qemu-system-i386 cpio socat tar md5sum ; do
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
if [ "${HEADLESS}" = no ] ; then
	[ -n "${DISPLAY}" ] || die "--not-headless needs a DISPLAY"
	QEMU_DISPLAY="-display ${DISPLAY_BACKEND}"
else
	QEMU_DISPLAY="-display none"
fi
KERNEL=`cd \`dirname "${KERNEL}"\` && pwd`/`basename "${KERNEL}"`

WORK=`mktemp -d` || die "cannot create work directory"
trap cleanup EXIT INT TERM
MONITOR="${WORK}/monitor.sock"
SERIAL="${WORK}/serial.log"
VGA="${WORK}/vga.bin"

# send a command to the Qemu monitor, the file name has to be quoted, the
# monitor parses unquoted arguments as expressions
mon() {
	printf '%s\n' "$1" | socat -T5 - UNIX-CONNECT:"${MONITOR}" >/dev/null 2>&1
}

# dump the VGA text buffer, not a 'screendump', the rendered image contains
# the blinking cursor and never compares equal twice in a row
screen_md5() {
	mon "pmemsave 0xb8000 4000 \"${VGA}\""
	sleep 1
	md5sum "${VGA}" 2>/dev/null | cut -d' ' -f1
}

# the text of the screen, the boot loader prints there and nowhere else
screen_text() {
	mon "pmemsave 0xb8000 4000 \"${VGA}\""
	sleep 1
	od -An -v -tu1 -N4000 "${VGA}" 2>/dev/null | awk '{
		for( i = 1; i <= NF; i++ ) {
			n++
			if( n % 2 == 1 ) printf "%c", ( $i >= 32 && $i < 127 ) ? $i : 32
		}
	}' | fold -w80 | sed -e 's/  *$//' -e '/^$/d'
}

# the boot loader prints to the screen only, so we detect the 'insert next
# floppy' prompt by the screen going quiet, a floppy is read in well under a
# second, so three identical screens in a row mean it is waiting for a key
wait_for_prompt() {
	previous=
	same=0
	waited=0
	while [ "${waited}" -lt 60 ] ; do
		current=`screen_md5`
		[ -z "${current}" ] && return 1
		if [ "${current}" = "${previous}" ] ; then
			same=`expr ${same} + 1`
			[ "${same}" -ge 3 ] && return 0
		else
			same=0
			previous=${current}
		fi
		waited=`expr ${waited} + 1`
	done
	return 1
}

# build the boot loader, do this in the work directory, assembling 'boot.asm'
# drops a 'boot.map' next to the current directory
echo "assembling boot loader.."
( cd "${WORK}" && nasm -o boot.img "${BASE}/src/boot.asm" ) || die "cannot assemble boot loader"

echo "building test ramdisk.."
nasm -f elf32 -o "${WORK}/sinit.o" "${TESTS_DIR}/sinit.asm" || die "cannot assemble sinit"
ld -m elf_i386 -o "${WORK}/sinit" "${WORK}/sinit.o" || die "cannot link sinit"
mkdir -p "${WORK}/root/bin" "${WORK}/root/dev"
cp "${WORK}/sinit" "${WORK}/root/bin/sinit"
if [ "${PAD_KB}" -gt 0 ] ; then
	dd if=/dev/urandom of="${WORK}/root/pad" bs=1024 count="${PAD_KB}" status=none
fi
( cd "${WORK}/root" && find . -print0 | cpio --null -o -H newc --quiet ) > "${WORK}/ramdisk.img" \
	|| die "cannot create ramdisk"

echo "creating floppy set.."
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
split -d -b "${FLOPPY_SIZE}" floppy.img floppy

# the last floppy is short, Qemu wants a full image
LAST=`ls floppy[0-9][0-9] | sort | tail -n 1`
truncate -s "${FLOPPY_SIZE}" "${LAST}"
DISKS=`ls floppy[0-9][0-9] | sort`
NDISKS=`echo "${DISKS}" | wc -l`
echo "kernel `stat -c%s bzImage` bytes, ramdisk `stat -c%s ramdisk.img` bytes, ${NDISKS} floppies"

echo "booting (cpu ${CPU}, mem ${MEM}, machine ${MACHINE}).."
qemu-system-i386 -cpu "${CPU}" -m "${MEM}" -machine "${MACHINE}" \
	-drive "file=${WORK}/floppy00,if=floppy,format=raw" \
	-monitor "unix:${MONITOR},server,nowait" \
	-serial "file:${SERIAL}" \
	${QEMU_DISPLAY} -no-reboot >"${WORK}/qemu.out" 2>"${WORK}/qemu.err" &
QEMU_PID=$!

waited=0
while [ ! -S "${MONITOR}" ] ; do
	sleep 1
	waited=`expr ${waited} + 1`
	[ "${waited}" -gt 10 ] && die "Qemu monitor did not appear"
done

# feed the remaining floppies, the loader asks for each of them in turn
for disk in ${DISKS} ; do
	[ "${disk}" = floppy00 ] && continue
	if ! wait_for_prompt ; then
		KEEP=yes
		screen_text
		die "no floppy change prompt before ${disk}"
	fi
	before=`screen_md5`
	echo "  inserting ${disk}.."
	mon "change floppy0 \"${WORK}/${disk}\""
	sleep 1
	mon "sendkey ret"
	changed=no
	waited=0
	while [ "${waited}" -lt 30 ] ; do
		[ "`screen_md5`" != "${before}" ] && { changed=yes ; break ; }
		waited=`expr ${waited} + 1`
	done
	if [ "${changed}" = no ] ; then
		KEEP=yes
		screen_text
		die "loader did not continue after inserting ${disk}"
	fi
done

echo "waiting for the kernel to reach init.."
waited=0
while [ "${waited}" -lt "${BOOT_TIMEOUT}" ] ; do
	if grep -q "${MARKER}" "${SERIAL}" 2>/dev/null ; then
		echo
		echo "PASS: kernel booted and ran init from the ramdisk"
		grep -E "Linux version|Unpacking initramfs|Freeing initrd|${MARKER}" "${SERIAL}"
		wait_for_key
		exit 0
	fi
	kill -0 "${QEMU_PID}" 2>/dev/null || break
	sleep 1
	waited=`expr ${waited} + 1`
done

KEEP=yes
echo
echo "FAIL: '${MARKER}' not seen within ${BOOT_TIMEOUT}s"
echo "--- boot loader screen ---"
screen_text
echo "--- last lines of the serial log ---"
tail -n 20 "${SERIAL}" 2>/dev/null
wait_for_key
exit 1
