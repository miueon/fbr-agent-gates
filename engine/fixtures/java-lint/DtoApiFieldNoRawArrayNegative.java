import java.util.List;

public class DtoApiFieldNoRawArrayNegativeRequest {
    public List<String> imageUrls = List.of();

    void decode() {
        byte[] bytes = new byte[16];
        bytes[0] = 1;
    }
}
