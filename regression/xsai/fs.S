.globl _start
.macro check expected
  csrr t2,mstatus
  and t2,t2,t0
  li t3,\expected
  bne t2,t3,fail
.endm
_start:
  li t0,0x6000
  li t1,0x2000
  csrs mstatus,t1
  check 0x2000
  fmv.d.x ft0,zero
  check 0x6000

  li t1,0x4000
  csrw sstatus,t1
  check 0x4000
  fclass.d a1,ft0
  fmv.x.d a2,ft0
  lla t4,scratch
  fsd ft0,0(t4)
  check 0x4000
  fld ft1,0(t4)
  check 0x6000
  csrw sstatus,t1
  feq.d a3,ft1,ft0
  check 0x6000
  csrw sstatus,t1
  csrw fcsr,zero
  check 0x6000
  fdiv.d ft2,ft1,ft0
  csrw sstatus,t1
  check 0x4000

  li t1,0x12345678
  sb t1,1(t4)
  sh t1,2(t4)
  sw t1,4(t4)
  ld a4,0(t4)
  li a5,0x1234567856787800
  bne a4,a5,fail
  li a0,0
good: .word 0x6b
fail: j fail

.bss
.balign 8
scratch: .zero 8
