package vexriscv.plugin

import spinal.core._
import vexriscv.VexRiscv

/**
 * Array of external interrupt lines behind a mask CSR and a pendings CSR.
 *
 * machineMaskInit / supervisorMaskInit set the reset value of the mask CSRs. The default (0) masks every line until
 * software writes the mask. An all-ones value ((BigInt(1) << arrayWidth) - 1) lets mie.MEIE / mie.SEIE alone gate the
 * lines, so firmware that only knows the standard CSRs can take external interrupts.
 */
class ExternalInterruptArrayPlugin(arrayWidth : Int = 32,
                                   machineMaskCsrId : Int = 0xBC0,
                                   machinePendingsCsrId : Int = 0xFC0,
                                   supervisorMaskCsrId : Int = 0x9C0,
                                   supervisorPendingsCsrId : Int = 0xDC0,
                                   machineMaskInit : BigInt = 0,
                                   supervisorMaskInit : BigInt = 0) extends Plugin[VexRiscv]{
  require(machineMaskInit >= 0 && machineMaskInit.bitLength <= arrayWidth, "machineMaskInit does not fit in arrayWidth bits")
  require(supervisorMaskInit >= 0 && supervisorMaskInit.bitLength <= arrayWidth, "supervisorMaskInit does not fit in arrayWidth bits")

  var externalInterruptArray : Bits = null

  override def setup(pipeline: VexRiscv): Unit = {
    externalInterruptArray = in(Bits(arrayWidth bits)).setName("externalInterruptArray")
  }

  override def build(pipeline: VexRiscv): Unit = {
    val csr = pipeline.service(classOf[CsrPlugin])
    val externalInterruptArrayBuffer = RegNext(externalInterruptArray)
    def gen(maskCsrId : Int, pendingsCsrId : Int, interruptPin : Bool, maskInit : BigInt) = new Area {
      val mask = Reg(Bits(arrayWidth bits)) init(B(maskInit, arrayWidth bits))
      val pendings = mask & externalInterruptArrayBuffer
      interruptPin.setAsDirectionLess() := pendings.orR
      csr.rw(maskCsrId, mask)
      csr.r(pendingsCsrId, pendings)
    }
    gen(machineMaskCsrId, machinePendingsCsrId, csr.externalInterrupt, machineMaskInit)
    if(csr.config.supervisorGen) gen(supervisorMaskCsrId, supervisorPendingsCsrId, csr.externalInterruptS, supervisorMaskInit)
  }
}
