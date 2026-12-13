import type {On} from "./withdraw"
import {register as withdraw} from "./withdraw"

export function register(on: On): void {
  withdraw(on)
}
