let using = acquire;
using[index] = value;
using.field = value;
using(value);
const {using: renamed, await: result} = source;
const object = {using, get: value, await: value};
