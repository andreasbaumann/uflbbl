; sinit.asm - minimal init for the automated boot test
;
; Built as a static i386 ELF binary and placed at '/bin/sinit' in the test
; ramdisk, which is where 'KERNEL_CMD_LINE' in 'boot.asm' points 'rdinit'.
; It creates '/dev/console' (the test ramdisk cannot carry a device node),
; prints a marker 'run_boot_test.sh' greps for in the serial log, and then
; powers the machine off so the test terminates on its own.
;
;	nasm -f elf32 -o sinit.o sinit.asm
;	ld -m elf_i386 -o sinit sinit.o

bits 32
global _start

%define SYS_exit	1
%define SYS_write	4
%define SYS_open	5
%define SYS_mknod	14
%define SYS_reboot	88
%define SYS_nanosleep	162

section .text
_start:
; mknod("/dev/console", S_IFCHR|0600, makedev(5, 1))
	mov eax, SYS_mknod
	mov ebx, path
	mov ecx, 020600o
	mov edx, 0x501
	int 0x80

; open("/dev/console", O_RDWR)
	mov eax, SYS_open
	mov ebx, path
	mov ecx, 2
	xor edx, edx
	int 0x80
	test eax, eax
	jns .have_fd
	mov eax, 1			; fall back to stdout
.have_fd:
	mov ebx, eax

; write(fd, MESSAGE_OK, MESSAGE_OK_SIZE)
	mov eax, SYS_write
	mov ecx, MESSAGE_OK
	mov edx, MESSAGE_OK_SIZE
	int 0x80

; nanosleep({ 2, 0 }, NULL), give the serial console time to drain
	mov eax, SYS_nanosleep
	mov ebx, timespec
	xor ecx, ecx
	int 0x80

; reboot(LINUX_REBOOT_MAGIC1, LINUX_REBOOT_MAGIC2, LINUX_REBOOT_CMD_POWER_OFF, NULL)
	mov eax, SYS_reboot
	mov ebx, 0xfee1dead
	mov ecx, 672274793
	mov edx, 0x4321fedc
	xor esi, esi
	int 0x80

; not reached unless the kernel cannot power off, halt instead of exiting,
; an exiting PID 1 would panic the kernel and bury the marker in a backtrace
.hang:
	jmp .hang

section .data
path:
	db "/dev/console", 0
MESSAGE_OK:
	db 13, 10, "UFLBBL_BOOT_OK: sinit running as PID 1", 13, 10
MESSAGE_OK_SIZE equ $-MESSAGE_OK
timespec:
	dd 2, 0
