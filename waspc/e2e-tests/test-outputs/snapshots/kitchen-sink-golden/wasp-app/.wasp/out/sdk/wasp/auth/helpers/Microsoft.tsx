
import { config } from '../../client/index.js'
import { SocialButton } from '@wasp/lib-client'
import * as SocialIcons from '@wasp/lib-client'

// PUBLIC API
export const signInUrl: string = `${config.apiUrl}/api/auth/microsoft/login`

// PUBLIC API
export function SignInButton(): React.JSX.Element {
  return (
    <SocialButton href={signInUrl}>
      <SocialIcons.Microsoft />
    </SocialButton>
  )
}
