function A() {
  // ruleid: tsx-jsx-ampersand-and-entity
  return <div>Review & Create &#128203;</div>;
}

function B(ok: boolean) {
  return ok ?
    // ruleid: tsx-jsx-ampersand-and-entity
    (<div>
      {/* ruleid: tsx-jsx-ampersand-and-entity */}
      <span>&#128203;</span>
      <input title="&#128203;" />
    </div>) : null;
}

function C() {
  // ruleid: tsx-jsx-ampersand-and-entity
  return <div>&</div>;
}
