public class BoMutationOperatorRequiredNegative {
    public class BOCreateUserRequest {
        @NotNull
        @NotBlank
        @Property(name = "operator")
        public String operator;

        @NotBlank
        @Property(name = "notice_id")
        public String noticeId;
    }

    public class BOGetUserRequest {
        @Property(name = "email")
        public String email;
    }
}

@interface NotBlank {
}

@interface NotNull {
}

@interface Property {
    String name();
}
