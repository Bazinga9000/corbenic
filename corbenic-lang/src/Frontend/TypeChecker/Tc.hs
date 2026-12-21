module Frontend.TypeChecker.Tc where

import Control.Lens
import Control.Monad.Except
import Control.Monad.RWS
import Data.Map qualified as M
import Frontend.Flags
import Frontend.TypeChecker.Error
import Frontend.TypeChecker.Subst
import Frontend.TypeChecker.KindSubst
import Frontend.TypeChecker.Types
import Syntax.Identifier
import Syntax.Location
import Syntax.Surface

-- the type checker monad
type Tc a = RWST TcEnv TcWriter TcState (Except TypeCheckerError) a

-- the type checker **writer**
-- logs warnings, also logs constraints for later solving
data TcWriter = TcWriter
    { twPreds :: [Pred]
    , twWarnings :: [TypeCheckerWarning]
    }

instance Semigroup TcWriter where
    TcWriter p1 w1 <> TcWriter p2 w2 = TcWriter (p1 <> p2) (w1 <> w2)

instance Monoid TcWriter where
    mempty = TcWriter [] []

tellPreds :: [Pred] -> Tc ()
tellPreds ps = tell (TcWriter ps [])

warn :: TypeCheckerWarning -> Tc ()
warn w = tell (TcWriter [] [w])

-- clear only the constraints (for the letrec/generalize pattern), keeping warnings
censorPreds :: Tc a -> Tc a
censorPreds = censor (\w -> w{twPreds = []})

-- the type checker **state**
data TcState = TcState
    { _metaN :: Natural
    , _rigidN :: Natural
    , _kindN :: Natural
    , _identN :: Natural
    , _currentSubst :: Subst
    , _kindSubst :: KSubst
    }

-- the type checker **environment**
data TcEnv = TcEnv
    { _tcTerms :: Map Identifier Scheme -- term values (incl. constructors)
    , _tcTyCons :: Map Identifier CorbenicKind -- type constructors in scope
    , _tcClasses :: Map Identifier ClassDef
    , _tcInstances :: Map Identifier [InstanceDef] -- by class name
    , _tcAliases :: Map Identifier ([Located Identifier], SurfaceType Span) -- type aliases (expanded on use)
    , _tcConstraintAliases :: Map Identifier ConstraintAlias
    , _tcTypeVars :: Map Identifier TypeVar -- locally bound type variables
    , _flags :: FrontendFlags
    }

makeLenses ''TcState
makeLenses ''TcEnv

-- generate a fresh name by incrementing a lens and applying a ctor
freshName :: (Natural -> a) -> Lens' TcState Natural -> Tc a
freshName ctor l = ctor <$> ((l %= (+ 1)) *> use l)

-- spawn a fresh typeVar
freshVar :: (Natural -> TypeVarName) -> Lens' TcState Natural -> Span -> CorbenicKind -> Tc TypeVar
freshVar ctor l sp k = do
    mn <- freshName ctor l
    return $
        TypeVar
            { tvName = mn
            , tvSpan = sp
            , tvKind = k
            }

-- spawn a fresh metavariable TVar
freshMetavarTV :: Span -> CorbenicKind -> Tc TypeVar
freshMetavarTV = freshVar Metavar metaN

-- spawn a fresh metavariable CorbenicType
freshMetavar :: Span -> CorbenicKind -> Tc CorbenicType
freshMetavar sp k = CTVar <$> freshMetavarTV sp k

-- spawn a fresh rigid TVar
freshRigidTV :: Span -> CorbenicKind -> Tc TypeVar
freshRigidTV = freshVar Rigid rigidN

-- spawn a fresh rigid / skolem CorbenicType
freshRigid :: Span -> CorbenicKind -> Tc CorbenicType
freshRigid sp k = CTVar <$> freshRigidTV sp k

-- spawn a fresh kind variable
freshKind :: Tc CorbenicKind
freshKind = do
    n <- use kindN
    kindN %= (+ 1)
    return . CKVar . KindVar $ n

freshIdentifier :: Tc Identifier
freshIdentifier = freshName IdentGenerated identN

-- locally bind an identifier to a fresh type variable within a given typechecker computation
bindToTVar :: Annotated Span Identifier -> Tc a -> Tc (TypeVar, a)
bindToTVar (Annotated bsp ident) t = do
    k <- freshKind
    tv <- freshMetavarTV bsp k
    a <- local (over tcTypeVars (M.insert ident tv)) t
    return (tv, a)

-- locally bind an identifier to a fresh rigid variable within a given typechecker computation
bindToRigid :: Annotated Span Identifier -> Tc a -> Tc (TypeVar, a)
bindToRigid (Annotated bsp ident) t = do
    k <- freshKind
    tv <- freshRigidTV bsp k
    a <- local (over tcTypeVars (M.insert ident tv)) t
    return (tv, a)

-- bind many rigids at once to fresh metavars in a given typechecker computation (allowed to read the variables)
bindManyMVars :: [Annotated Span Identifier] -> ([TypeVar] -> Tc a) -> Tc ([TypeVar], a)
bindManyMVars ((Annotated bsp ident) : is) f = do
    tv <- freshKind >>= freshMetavarTV bsp
    (tvs', a) <- local (over tcTypeVars (M.insert ident tv)) (bindManyMVars is (f . (tv :)))
    return (tv : tvs', a)
bindManyMVars [] f = f [] <&> ([],)

-- bind many rigids at once to fresh rigids in a given typechecker computation (allowed to read the variables)
bindManyRigids :: [Annotated Span Identifier] -> ([TypeVar] -> Tc a) -> Tc ([TypeVar], a)
bindManyRigids ((Annotated bsp ident) : is) f = do
    tv <- freshKind >>= freshRigidTV bsp
    (tvs', a) <- local (over tcTypeVars (M.insert ident tv)) (bindManyRigids is (f . (tv :)))
    return (tv : tvs', a)
bindManyRigids [] f = f [] <&> ([],)
