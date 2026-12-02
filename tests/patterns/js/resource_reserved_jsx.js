// ERROR: match
const first = <class default={value}><UI.default /></class>;
// ERROR: match
const second = <class default={other}>text</class>;
const other = <class different={value} />;
const different = <Other default={value} />;
