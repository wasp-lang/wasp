import { createAction } from '../../middleware/operations.js'
import slowCall from "../../actions/slowCall.js"

export default createAction(slowCall)
