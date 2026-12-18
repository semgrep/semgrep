// ruleid: guarded-function
#[graphql(guard = "AuthenticationGuard::default()")]
async fn free_function() -> bool { true }

struct QueryRoot;

impl QueryRoot {
    // ruleid: guarded-function
    #[graphql(guard = "AuthenticationGuard::default()")]
    async fn guarded_method(&self) -> bool { true }

    // ruleid: missing-guard
    async fn unguarded_method(&self) -> bool { true }
}
