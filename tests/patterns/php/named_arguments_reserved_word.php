<?php

//ERROR: match
changed(previous: "a", new: "b");

//OK
changed(previous: "a", new: "c");

//OK
changed(previous: "b", next: "b");
