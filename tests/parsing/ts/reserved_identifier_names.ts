const object = {class: value, default: other};
object.class = object?.default;
type ReturnTypeQuery = typeof object.return;
type QualifiedDefault = Namespace.default;
export {value as default} from "source";
import {default as imported} from "source";

@Namespace.default
class Decorated {}
