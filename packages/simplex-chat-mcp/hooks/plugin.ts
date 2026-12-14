import type {On as UsageOn} from "./usage"
import type {On as WithdrawOn} from "./withdraw"
import {register as registerUsage} from "./usage"
import {register as withdraw} from "./withdraw"

export function register(on: UsageOn & WithdrawOn): void {
  registerUsage(on)
  withdraw(on)
}
