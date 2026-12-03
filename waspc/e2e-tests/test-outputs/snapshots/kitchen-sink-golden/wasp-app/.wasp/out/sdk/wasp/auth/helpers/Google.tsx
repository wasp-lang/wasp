
import { config } from '../../client/index.js'
import { SocialButton } from '@wasp/sdk/browser'
import * as SocialIcons from '@wasp/sdk/browser'

// PUBLIC API
export const signInUrl: string = `${config.apiUrl}/auth/google/login`

// PUBLIC API
export function SignInButton(): React.JSX.Element {
  return (
    <SocialButton href={signInUrl}>
      <SocialIcons.Google />
    </SocialButton>
  )
}
