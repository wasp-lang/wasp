import type { EmailFromField } from '@wasp/server'

// PRIVATE API
export function getDefaultFromField(): EmailFromField {
  return {
    email: "kitchen-sink@wasp.sh",
  }
}
