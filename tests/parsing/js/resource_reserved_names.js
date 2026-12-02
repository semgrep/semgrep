const object = {class: value, default: other};
object.class = object?.default;
export {value as default} from "source";
import {default as imported} from "source";
const view = <class default={value}><UI.default class={other} /></class>;
