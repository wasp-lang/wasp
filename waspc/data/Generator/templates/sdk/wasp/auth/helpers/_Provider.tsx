{{={= =}=}}

import { config } from '../../client/index.js'
import { SocialButton } from '@wasp/client'
import * as SocialIcons from '@wasp/client'

// PUBLIC API
export const signInUrl: string = `${config.apiUrl}{= signInPath =}`

// PUBLIC API
export function SignInButton(): React.JSX.Element {
  return (
    <SocialButton href={signInUrl}>
      <SocialIcons.{= displayName =} />
    </SocialButton>
  )
}
