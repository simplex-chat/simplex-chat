import type {On as UsageOn} from "./usage"
import {register as registerUsage} from "./usage"

export function register(on: UsageOn): void {
  registerUsage(on)
}
