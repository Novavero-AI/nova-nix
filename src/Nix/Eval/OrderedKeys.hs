-- | Keys held in order under a comparison that runs in a monad and may
-- fail, as upstream's @prim_genericClosure@ holds the keys it has seen in a
-- @std::map@ ordered by @CompareValues@ (primops.cc at 2.36.0).
--
-- Which keys an insertion compares the new one with is observable: a
-- comparison of two values upstream cannot order fails, and its message
-- prints both.  So the keys are held as libstdc++, which upstream's Linux
-- builds link, holds a @std::map@: in a red-black tree that is rebalanced
-- after an insertion as CLRS's RB-INSERT-FIXUP rebalances one, where an
-- insertion finds its place by the comparisons libstdc++ finds it by
-- ('insertKey').  libc++, which upstream's macOS builds link, stops at a
-- key that orders the same where libstdc++ descends on.  The two take the
-- same keys under a strict weak order, and differ only where
-- @CompareValues@ is not one, as among integers past 2^53 and the float
-- they equal.
module Nix.Eval.OrderedKeys
  ( OrderedKeys,
    noKeys,
    insertKey,
    keysInOrder,
  )
where

-- | A node's colour.
data Colour = Red | Black

-- | Keys in order, each with the element it came with.  The root is black
-- and no red node has a red child.
data OrderedKeys key element
  = Leaf
  | Node !Colour !(OrderedKeys key element) !key !element !(OrderedKeys key element)

-- | Which child of a node a descent went on to.
data Side = OnLeft | OnRight

-- | A node a descent passed: the side it left by, and the node's colour,
-- key, element and other child.
data Step key element = Step !Side !Colour !key !element !(OrderedKeys key element)

-- | No keys.
noKeys :: OrderedKeys key element
noKeys = Leaf

-- | The keys in order, least first, each with its element.
keysInOrder :: OrderedKeys key element -> [(key, element)]
keysInOrder = go []
  where
    go after Leaf = after
    go after (Node _ left key element right) = go ((key, element) : go after right) left

-- | Add a key with its element under the comparison given, which says
-- whether its first argument orders below its second.  The answer is
-- 'Nothing' when a key that orders neither below nor above the new one is
-- held already.
--
-- The comparisons are those of libstdc++'s @_M_get_insert_unique_pos@
-- (stl_tree.h): the new key against each key on the way down from the
-- root, and then the last key it did not order below against the new key,
-- which is held already unless that key orders below it.  libstdc++ then
-- compares the new key with its parent once more to pick the side
-- (@_M_insert_@), a pair it has compared already, so nothing is learnt or
-- refused there and it is not made again here.
insertKey :: (Monad m) => (key -> key -> m Bool) -> key -> element -> OrderedKeys key element -> m (Maybe (OrderedKeys key element))
insertKey below key element = descend [] Nothing
  where
    descend path notBelow Leaf = do
      absent <- maybe (pure True) (`below` key) notBelow
      pure (if absent then Just (fixUp Leaf key element Leaf path) else Nothing)
    descend path notBelow (Node colour left nodeKey nodeElement right) = do
      goesLeft <- key `below` nodeKey
      if goesLeft
        then descend (Step OnLeft colour nodeKey nodeElement right : path) notBelow left
        else descend (Step OnRight colour nodeKey nodeElement left : path) (Just nodeKey) right

-- | The tree with a red node of the given children, key and element put
-- below the path given, nearest node first, rebalanced as CLRS's
-- RB-INSERT-FIXUP does it.  A red node under a red parent has a
-- grandparent.  When its uncle is red, the parent and the uncle turn
-- black and the grandparent red, which is then the node to look at.
-- Otherwise one or two rotations put the middle key of the three in the
-- grandparent's place, black, over the other two, red.  A node that
-- comes to the root is black.
fixUp :: OrderedKeys key element -> key -> element -> OrderedKeys key element -> [Step key element] -> OrderedKeys key element
fixUp left key element right (Step side Red parentKey parentElement sibling : Step parentSide _ grandKey grandElement uncle : above) =
  case uncle of
    Node Red uncleLeft uncleKey uncleElement uncleRight ->
      let parent = below side Black parentKey parentElement sibling
          blackUncle = Node Black uncleLeft uncleKey uncleElement uncleRight
       in case parentSide of
            OnLeft -> fixUp parent grandKey grandElement blackUncle above
            OnRight -> fixUp blackUncle grandKey grandElement parent above
    _ -> rebuild above $ case (parentSide, side) of
      (OnLeft, OnLeft) -> Node Black node parentKey parentElement (Node Red sibling grandKey grandElement uncle)
      (OnLeft, OnRight) -> Node Black (Node Red sibling parentKey parentElement left) key element (Node Red right grandKey grandElement uncle)
      (OnRight, OnRight) -> Node Black (Node Red uncle grandKey grandElement sibling) parentKey parentElement node
      (OnRight, OnLeft) -> Node Black (Node Red uncle grandKey grandElement left) key element (Node Red right parentKey parentElement sibling)
  where
    node = Node Red left key element right
    below OnLeft colour nodeKey nodeElement other = Node colour node nodeKey nodeElement other
    below OnRight colour nodeKey nodeElement other = Node colour other nodeKey nodeElement node
fixUp left key element right [] = Node Black left key element right
fixUp left key element right path = rebuild path (Node Red left key element right)

-- | The tree a subtree is in, given the path down to it, nearest node
-- first.
rebuild :: [Step key element] -> OrderedKeys key element -> OrderedKeys key element
rebuild path subtree = foldl' attach subtree path
  where
    attach child (Step OnLeft colour key element right) = Node colour child key element right
    attach child (Step OnRight colour key element left) = Node colour left key element child
