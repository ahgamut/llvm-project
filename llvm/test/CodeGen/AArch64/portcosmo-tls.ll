; RUN: llc -mtriple=aarch64-linux-gnu -mattr=+portcosmo < %s | FileCheck %s --check-prefix=PORTCOSMO
; RUN: llc -mtriple=aarch64-linux-gnu -mattr=+portcosmo,+reserve-x28 < %s | FileCheck %s --check-prefix=PORTCOSMO
; RUN: llc -mtriple=aarch64-linux-gnu < %s | FileCheck %s --check-prefix=DEFAULT
; RUN: llc -mtriple=aarch64-linux-gnu -mattr=+portcosmo -stop-after=aarch64-expand-pseudo < %s | FileCheck %s --check-prefix=EXPAND

@local_exec_var = thread_local(localexec) global i64 0

declare ptr @llvm.thread.pointer.p0()

; PORTCOSMO-NOT: mrs
; PORTCOSMO-NOT: x28
; PORTCOSMO-LABEL: thread_pointer:
; PORTCOSMO: str x30, [sp, -16]!
; PORTCOSMO-NEXT: bl __get_tls_x0
; PORTCOSMO-NEXT: ldr x30, [sp], 16
; PORTCOSMO-NEXT: ret
; PORTCOSMO-NOT: mrs
; PORTCOSMO-NOT: x28

; DEFAULT-NOT: __get_tls
; DEFAULT-LABEL: thread_pointer:
; DEFAULT: mrs x0, TPIDR_EL0
; DEFAULT-NEXT: ret
; DEFAULT-NOT: __get_tls

define ptr @thread_pointer() {
  %tp = call ptr @llvm.thread.pointer.p0()
  ret ptr %tp
}

; PORTCOSMO-LABEL: local_exec:
; PORTCOSMO: str x30, [sp, -16]!
; PORTCOSMO-NEXT: bl __get_tls_x[[TP:[0-9]+]]
; PORTCOSMO-NEXT: ldr x30, [sp], 16
; PORTCOSMO-NEXT: add x[[TP]], x[[TP]], :tprel_hi12:local_exec_var
; PORTCOSMO-NEXT: add x[[TP]], x[[TP]], :tprel_lo12_nc:local_exec_var
; PORTCOSMO-NEXT: ldr x0, [x[[TP]]]
; PORTCOSMO-NEXT: ret
; PORTCOSMO-NOT: mrs
; PORTCOSMO-NOT: x28

; DEFAULT-LABEL: local_exec:
; DEFAULT: mrs x[[TP:[0-9]+]], TPIDR_EL0
; DEFAULT-NEXT: add x[[TP]], x[[TP]], :tprel_hi12:local_exec_var
; DEFAULT-NEXT: add x[[TP]], x[[TP]], :tprel_lo12_nc:local_exec_var
; DEFAULT-NEXT: ldr x0, [x[[TP]]]
; DEFAULT-NEXT: ret
; DEFAULT-NOT: __get_tls

; EXPAND: MOVbaseTLSPortCosmo

define i64 @local_exec() {
  %value = load i64, ptr @local_exec_var
  ret i64 %value
}
