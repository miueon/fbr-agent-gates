public class DtoApiFieldNoRawArrayNearMissNegative {
    private byte[] bytes;

    int decode() {
        String[] names = {"a"};
        return names[0].getBytes().length + bytes.length;
    }
}
